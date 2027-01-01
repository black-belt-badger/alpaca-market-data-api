{-# LANGUAGE OverloadedStrings #-}

-- | Corporate action mutations on the HTTPS streaming service. Supply
-- authentication and transport separately. Start with 'liveActions', then
-- use 'subscribeToCorporateActionsEventsSSE' and 'openActionStream'.
-- Pass chunks to 'feedSSE', decode each t'SSERecord' with 'decodeActionRecord'
-- and call 'finishSSE' on disconnect.
module Alpaca.Streaming.CorporateActions
  ( -- * Connection and inclusive replay
    Subscription (..), liveActions, Replay (..), StreamRequest (..)
  , subscribeToCorporateActionsEventsSSE, openActionStream, resumeSubscription
  , EventId, parseEventId, eventIdText, eventTypeText
    -- * Mutations
  , ActionEvent (..), Mutation (..), EventRegion (..), decodeActionRecord, processEvent
    -- * Incremental framing
  , SSEDecoder, SSERecord (..), SSEError (..), feedSSE, finishSSE, retryMilliseconds
  ) where

import Control.Monad (unless, when)
import Data.Aeson (FromJSON (..), Value (Array), withObject, withText, (.:))
import Data.Aeson.Types (parseEither)
import Data.Bifunctor (first)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as UTF8
import Data.Time (UTCTime)
import Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds)
import Alpaca.Json (decodeUniqueJson)
import Alpaca.Decimal (Decimal)
import Alpaca.Endpoint (Method (GET))
import Alpaca.MarketData.Common (MarketServer (..))
import Alpaca.MarketData.CorporateActions.Types
import Alpaca.MarketData.Internal (csv, optional)
import Alpaca.MarketData.Time (articleTime, timeText)
import Alpaca.Streaming.SSE

-- | Emission ULID, separate from the action identifier. Ordering compares
-- canonical text. Parsing cannot prove emission order within a millisecond.
-- 'processEvent' assumes increasing IDs for fresh events. An out-of-order
-- ID at or below the checkpoint will be skipped even if previously unseen.
-- Derived Show includes the raw replay ID. Redact it in subscriptions,
-- action events and request descriptions before logging.
newtype EventId = EventId Text deriving (Eq, Ord, Show)

-- | Canonical uppercase wire spelling, also suitable for Last-Event-Id.
eventIdText :: EventId -> Text
eventIdText (EventId value) = value

alphabet :: Text
alphabet = "0123456789ABCDEFGHJKMNPQRSTVWXYZ"

-- | Validate the 26-character Crockford Base32 ULID including its high bits.
-- Only uppercase letters from the ULID alphabet and digits are accepted.
-- Lowercase fails here and in JSON. Preserve checkpoint spelling exactly.
parseEventId :: Text -> Either Text EventId
parseEventId value
  | Text.length value == 26 && Text.head value <= '7'
    && Text.all (`Text.elem` alphabet) value = Right (EventId value)
  | otherwise = Left "invalid event ULID"

instance FromJSON EventId where
  parseJSON = withText "EventId" $ either (fail . Text.unpack) pure . parseEventId

-- The first ten characters encode Unix milliseconds. The constructor is private.
milliseconds :: EventId -> Integer
milliseconds = Text.foldl' step 0 . Text.take 10 . eventIdText
  where step n c = n * 32 + fromIntegral (Text.length (Text.takeWhile (/= c) alphabet))

-- | Without a starting point only new events arrive. Each optional upper
-- bound requires the matching kind of lower bound. Both ends are inclusive.
data Replay
  = Live -- ^ Listen for current changes.
  | Since UTCTime (Maybe UTCTime) -- ^ Start at a UTC instant with an optional inclusive end.
  | SinceId EventId (Maybe EventId) -- ^ Start at an emission ID with an optional inclusive end ID.
  deriving (Eq, Show)

-- | Type and region filters apply throughout replay and live delivery.
-- A reconnect header can start a replay by itself or override @since_id@.
data Subscription
  = -- | Select action types, region and replay bounds.
    Subscription
      { streamTypes :: [ActionType] -- ^ Action kinds to include in the subscription.
      , streamRegion :: Maybe Region -- ^ Geographic filter. Omission selects all regions for SSE.
      , streamReplay :: Replay -- ^ Live delivery or inclusive time or event ID bounds.
      , lastEventId :: Maybe EventId -- ^ Optional emission identifier to send as the resume header.
      }
  deriving (Eq, Show)

-- | All types and regions, live only.
liveActions :: Subscription
liveActions = Subscription [] Nothing Live Nothing

-- | Bodyless HTTPS request with an absolute URL, raw query pairs and
-- non-credential headers. The transport URL-encodes each query value once.
-- Derived Show exposes raw query values and headers, including
-- @Last-Event-Id@. Redact these before logging.
data StreamRequest
  = -- | Describe the authenticated GET before transport credentials are added.
    StreamRequest
      { streamMethod :: Method -- ^ HTTP verb for opening the event stream.
      , streamUrl :: Text -- ^ Absolute event stream endpoint before query encoding.
      , streamQuery :: [(Text, Text)] -- ^ Ordered query parameters for the selection.
      , streamHeaders :: [(Text, Text)] -- ^ Request headers before transport authentication.
      }
  deriving (Eq, Show)

-- | Describe the SSE GET. Supply the current UTC time to reject future
-- upper bounds, including the millisecond timestamp encoded in @until_id@.
-- The service specifies header precedence for ID replay only. Mixing a
-- timestamp and reconnect header is rejected as ambiguous.
-- Reject years outside 0000–9999 and invalid UTC times, including
-- leap seconds outside the end of a UTC month. Reject an upper bound
-- earlier than the effective lower bound. For ID replay a supplied
-- @Last-Event-Id@ replaces the lower bound even though @since_id@
-- is still sent. Validate restored time requests before resuming by ID.
subscribeToCorporateActionsEventsSSE :: MarketServer -> UTCTime -> Subscription
                                   -> Either Text StreamRequest
subscribeToCorporateActionsEventsSSE server now sub = do
  let header = lastEventId sub
      origin = case server of
        MarketProduction -> "https://stream.data.alpaca.markets"
        MarketSandbox -> "https://stream.data.sandbox.alpaca.markets"
  bounds <- case streamReplay sub of
    Live -> pure []
    Since start end -> do
      when (header /= Nothing) $ Left "choose either timestamp or ID replay"
      lower <- timeText start
      upper <- traverse timeText end
      when (maybe False (\t -> t < start || t > now) end) $ Left "invalid until"
      pure $ ("since",lower) : optional "until" upper
    SinceId start end -> do
      let effective = maybe start id header
          nowMillis = floor (utcTimeToPOSIXSeconds now * 1000)
      when (maybe False (\i -> i < effective || milliseconds i > nowMillis) end) $
        Left "invalid until_id"
      pure $ ("since_id", eventIdText start) : optional "until_id" (eventIdText <$> end)
  pure StreamRequest
    { streamMethod = GET
    , streamUrl = origin <> "/v1beta1/events/corporate-actions"
    , streamQuery = csv "type" eventTypeText (streamTypes sub)
        ++ optional "region" (regionText <$> streamRegion sub) ++ bounds
    , streamHeaders = ("Accept","text/event-stream") :
        optional "Last-Event-Id" (eventIdText <$> header)
    }

-- | Start framing only after HTTP 200 and a text/event-stream media type.
-- Supply the response status and Content-Type header, including any parameters.
openActionStream :: Int -> Text -> Either Text SSEDecoder
openActionStream status contentType = do
  unless (status == 200) $ Left "expected HTTP 200 for action stream"
  unless (Text.toLower (Text.strip (Text.takeWhile (/= ';') contentType)) == "text/event-stream") $
    Left "expected text/event-stream"
  pure newSSEDecoder

-- | Reconnect using the last successfully processed ID. For a bounded
-- timestamp window, repeat the original window to keep its required @since@
-- and @until@ together. In both cases use 'processEvent' to skip overlap.
-- For bounded ID replay, a checkpoint equal to @until_id@ already
-- records that terminal event. Reopening sets equal inclusive bounds.
-- Redelivery depends on retention. A later checkpoint makes the request builder
-- return 'Left'. Track completion separately. A clean 'finishSSE' result
-- only confirms framing, even on an empty connection.
-- Unbounded 'Since' switches to header-only ID replay and drops the
-- original time bound. Without a successful checkpoint keep the original
-- selection on failure. Falling back to 'liveActions' can skip history.
-- With no checkpoint, reopening live-only starts at new emissions and
-- may miss the failed event. Validate a restored timestamp selection before
-- converting it. Header-only replay no longer checks that original time.
-- For ID selections a supplied @Last-Event-Id@ replaces @since_id@
-- as the inclusive lower bound even if earlier. Keep the upper bound.
-- For bounded replay the Client can finish on the terminal ID or a
-- complete, explicitly length-delimited or chunked HTTP body with clean
-- SSE framing. An ambiguous socket EOF is a gap. Keep the last checkpoint.
resumeSubscription :: EventId -> Subscription -> Subscription
resumeSubscription checkpoint sub = case streamReplay sub of
  Since _ (Just _) -> sub
  Since _ Nothing -> sub { streamReplay = Live, lastEventId = Just checkpoint }
  _ -> sub { lastEventId = Just checkpoint }

-- | Operation on the underlying corporate action.
data Mutation
  = Insert -- ^ New action.
  | Update -- ^ Revision of an existing action.
  | Delete -- ^ Removal of an action.
  deriving (Eq, Show)
instance FromJSON Mutation where
  parseJSON = withText "Mutation" $ \x -> case x of
    "insert" -> pure Insert
    "update" -> pure Update
    "delete" -> pure Delete
    _ -> fail "unknown corporate action mutation"

-- | Unlike the region filter, an emitted event always has one specific region.
data EventRegion
  = EventUS -- ^ US emission.
  | EventNonUS -- ^ Non-US emission.
  deriving (Eq, Show)
instance FromJSON EventRegion where
  parseJSON = withText "EventRegion" $ \x -> case x of
    "us" -> pure EventUS
    "non_us" -> pure EventNonUS
    _ -> fail "invalid event region"

-- | A single emission, with exact decimal strings in the payload. Unknown
-- discriminators and malformed known variants fail without advancing a cursor.
-- An event less than a picosecond past an inclusive upper bound can
-- compare equal to it, even at a whole second. For exact comparisons
-- check the original JSON time before decoding. The Client callback
-- receives the already truncated time.
data ActionEvent
  = -- | One emission with its own identity and a corporate action payload.
    ActionEvent
      { eventId :: EventId -- ^ Unique identifier of this emission, distinct from the action ID.
      , emittedAt :: UTCTime -- ^ Emission time in UTC. RFC 3339 fractions are truncated after twelve digits.
      , mutation :: Mutation -- ^ Whether this emission inserts, revises or removes an action.
      , eventRegion :: EventRegion -- ^ Region reported for this emission.
      , eventType :: ActionType -- ^ Action category reported on the wire.
      , eventAction :: CorporateAction Decimal -- ^ Action described by the emission.
      }
  deriving (Eq, Show)

instance FromJSON ActionEvent where
  parseJSON = withObject "ActionEvent" $ \o -> do
    tag <- o .: "event_type"
    kind <- maybe (fail "unknown corporate action event_type") pure $
      lookup tag [(eventTypeText k,k) | k <- [minBound..maxBound]]
    ActionEvent <$> o .: "event_id" <*> articleTime "at" o <*> o .: "action"
      <*> o .: "region" <*> pure kind <*> (o .: "ca" >>= parseStreamAction kind)

-- | Decode one framed JSON object or an ordered array as in the specification.
-- A malformed element fails the whole record. Never use an SSE @id:@ line
-- in place of the JSON @event_id@.
-- Only 'sseData' is decoded. The SSE event name and ID are ignored.
-- An empty array is valid and produces no emissions.
decodeActionRecord :: SSERecord -> Either Text [ActionEvent]
decodeActionRecord record = first Text.pack $ do
  value <- decodeUniqueJson (UTF8.encodeUtf8 (sseData record))
  case value of
    Array _ -> parseEither parseJSON value
    _ -> pure <$> parseEither parseJSON value

-- | Process one event from an ordered stream. Supply the previous successful
-- checkpoint and state (initially @Nothing@ and your initial state). Skip
-- inclusive duplicates and older emissions. Only a successful handler yields
-- a new checkpoint. Persist it with the result before processing the next
-- event, including within a batch. Keep checkpoints scoped to one selection.
-- Neither record decoding nor this fold checks a subscription. Before
-- committing a fresh emission, check its region, action type and effective
-- replay bounds in your handler. Preserve original timestamp limits
-- across reconnects. For ID replay use the inclusive @Last-Event-Id@
-- when present instead of @since_id@, and still enforce @until_id@.
-- A failed check must leave the checkpoint unchanged.
processEvent :: (s -> ActionEvent -> Either e s) -> (Maybe EventId, s) -> ActionEvent
             -> Either e (Maybe EventId, s)
processEvent handle current@(checkpoint, state) event
  | maybe False (>= eventId event) checkpoint = Right current
  | otherwise = do
      updated <- handle state event
      pure (Just (eventId event), updated)
