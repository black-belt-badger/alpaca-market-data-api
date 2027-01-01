{-# LANGUAGE OverloadedStrings #-}

-- | Pure, message-authenticated Basic sessions. Drive one session per
-- connection. Use 'streamUrl' with 'Production' and send 'contentType'
-- in the handshake. The caller supplies complete, reassembled messages,
-- elapsed seconds since connection, credentials and all transport policy.
module Alpaca.Streaming.WebSocket
  ( BasicSession, newSession, sessionPhase, subscriptions, updateRejection, converged
  , contentType, Frame (..), authenticate, setSubscriptions, nextSubscription
  , receiveFrame, disconnect
  , SessionEvent (..), Delivery (..), Payload (..)
  ) where

import Control.Monad (unless, when)
import Data.Aeson (Value, encode)
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import qualified Data.ByteString.Lazy as Lazy
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import Data.Time (NominalDiffTime)

import Alpaca.Streaming.Events
import Alpaca.Streaming.MarketData
import Alpaca.Streaming.News
import Alpaca.Streaming.Options
import Alpaca.Streaming.Session

-- | Message payloads, excluding WebSocket headers. Outbound authentication
-- frames contain secrets, so there is deliberately no 'Show' instance.
data Frame
  = JsonFrame ByteString -- ^ JSON message bytes.
  | MessagePackFrame ByteString -- ^ Binary MessagePack bytes.

-- | HTTP handshake header for the encoding selected by this session.
contentType :: StreamFeed -> (Text, Text)
contentType feed = ("Content-Type", case streamEncoding feed of
  JsonOrMsgPack -> "application/json"
  MsgPackOnly -> "application/msgpack")

-- | The parsed value beside a payload in 'DataEvent' retains extra fields.
data Payload
  = Market MarketPayload -- ^ A market update, including crypto and event contracts.
  | Article StreamingNews -- ^ A news story or revision.
  | OptionTradeData OptionTrade -- ^ A reported option execution.
  | OptionQuoteData OptionQuote -- ^ An option bid and ask update.
  deriving (Eq, Show)

-- | Compare against the last full acknowledgement, even during an update.
-- Automatic stock trade events match the trades subscription.
-- News matches if any article symbol is acknowledged or if the wildcard
-- is acknowledged. Symbol-less articles match only the wildcard.
data Delivery
  = Matched -- ^ Matches the confirmed subscriptions.
  | Unsolicited -- ^ Does not match the confirmed subscriptions.
  deriving (Eq, Show)

-- | Only 'DataEvent' with 'Matched' represents known, subscribed data.
-- Acknowledgement establishes the active set, which can still differ from
-- intent if the caller changed it while a command was in flight.
-- For a valid session and connection age, the following rules apply only
-- to a decoded batch containing a single provider error and nothing else.
-- During a pending update, codes 400, 405, 410, 413 and 414 produce
-- 'UpdateRejected'. The session retains its last confirmed snapshot.
-- This does not verify subsequent delivery on the socket. Call 'setSubscriptions' to resolve the refusal before
-- sending another change. Other codes such as 406 produce 'SessionFailed',
-- as does any provider error outside an update.
data SessionEvent
  = Connected -- ^ The provider sent its welcome message.
  | Authenticated -- ^ The provider accepted authentication.
  | Acknowledged -- ^ The provider confirmed the subscription snapshot.
  | UpdateRejected ProtocolProblem -- ^ A subscription change failed.
  | SessionFailed ProtocolProblem -- ^ The session failed with a protocol error.
  | PossibleGap -- ^ Updates may be missing. Discard local books and require a fresh reset.
  | DataEvent Delivery Payload Value -- ^ Delivery classification, decoded payload and original parsed value.
  | UnknownEvent Text Value -- ^ A new tag with its parsed payload.
  deriving (Eq, Show)

data Pending
  = Idle
  | Authenticating
  | Updating (Map StreamChannel (Set Text))
  deriving (Eq, Show)

-- | No credentials, diagnostic text, timers or socket handles are retained.
data BasicSession = Session SessionPhase Pending SubscriptionState (Maybe ProtocolProblem)
  deriving (Eq, Show)

-- | Current handshake phase, including terminal provider failures.
sessionPhase :: BasicSession -> SessionPhase
sessionPhase (Session phase _ _ _) = phase

-- | Both the latest intent and the last confirmed full snapshot.
subscriptions :: BasicSession -> SubscriptionState
subscriptions (Session _ _ state _) = state

-- | A refused change stays blocked across connections until the caller
-- explicitly replaces or confirms intent with 'setSubscriptions'.
updateRejection :: BasicSession -> Maybe ProtocolProblem
updateRejection (Session _ _ _ reason) = reason

-- | Ready, with no pending command or rejection and exact agreement.
converged :: BasicSession -> Bool
converged (Session SessionReady Idle state Nothing) = subscriptionsConverged state
converged _ = False

-- | Start at 'AwaitingWelcome' with 'StreamTest' or a feed in
-- 'basicProductionFeeds'. Other feeds return 'Left'. Empty intent is
-- allowed. Nonempty intent must pass 'subscriptionMessage' validation.
-- For stocks, use at most 30 distinct symbols across all channels and
-- no wildcard. Use at most 200 indicative option quote symbols. Only
-- @FAKEPACA@ is valid on the test feed. Violations return 'Left'.
--
-- Offline example with @OverloadedStrings@. Import @Text@ from "Data.Text",
-- "Alpaca.Streaming.MarketData" and "Alpaca.Streaming.WebSocket". Pass
-- dummy credentials, welcome and authentication messages, then a short
-- list of synthetic messages ending with a subscription reply or EOF.
-- This offline walk uses a fixed connection age and discards outgoing
-- frames. A transport sends them once and measures actual elapsed time.
-- Keep reading through early data. The example collects these events for
-- inspection. An application can handle them as they arrive. Acknowledgement
-- ends the fixture with a simulated disconnect. Exhaustion also disconnects.
-- Inspect 'Right' for 'SessionFailed' and 'UpdateRejected' as well as a gap.
-- This short fixture returns only 'Left' on a malformed later message and
-- loses its accumulated list. In a transport, handle successful frames as
-- they arrive. Keep their results outside the next call, discard the failed
-- connection and surface 'PossibleGap' via 'disconnect' on the last good state.
--
-- @
-- walkBars :: Text -> Text -> Frame -> Frame -> [Frame] -> Either Text (BasicSession, [SessionEvent])
-- walkBars key secret welcome accepted replies = do
--   start <- newSession StockIex [(Bars, [\"AAPL\"])]
--   step start welcome Connected login
--   where
--     login ready = do
--       (pending, _) <- authenticate 1 key secret ready
--       step pending accepted Authenticated subscribe
--     subscribe active = do
--       command <- nextSubscription active
--       case command of
--         Nothing -> Left \"expected a subscription command\"
--         Just (sent, _) -> wait sent [] replies
--     wait session seen [] = finish session seen
--     wait session seen (frame : rest) = do
--       (updated, events) <- receiveFrame 1 frame session
--       let accumulated = seen ++ events
--       case events of
--         [Acknowledged] -> finish updated accumulated
--         [UpdateRejected _] -> Right (updated, accumulated)
--         [SessionFailed _] -> Right (updated, accumulated)
--         _ -> wait updated accumulated rest
--     finish session seen =
--       let (reset, gap) = disconnect session in Right (reset, seen ++ [gap])
--     step session frame expected proceed = do
--       (updated, events) <- receiveFrame 1 frame session
--       if events == [expected] then proceed updated else Right (updated, events)
-- @
-- A lone wildcard on Kalshi can pass local validation. The provider
-- rejects it with code 405 when the subscription has a symbol limit.
-- Choose explicit contract symbols.
-- Kalshi stream symbols use uppercase letters, digits, dashes and
-- periods. Local checks do not enforce this full provider grammar.
-- For example, lowercase can pass locally and receive stream code 400.
newSession :: StreamFeed -> [(StreamChannel, [Text])] -> Either Text BasicSession
newSession feed channels = do
  unless (feed == StreamTest || feed `elem` basicProductionFeeds) $
    Left "not a Basic stream"
  state <- newSubscriptionState feed channels
  checkLimits state
  pure (Session AwaitingWelcome Idle state Nothing)

checkLimits :: SubscriptionState -> Either Text ()
checkLimits state
  | isStockStream feed && (Set.member "*" symbols || Set.size symbols > 30) =
      Left "Basic stocks allow 30 distinct explicit symbols across channels"
  | feed == OptionIndicative && maybe False ((> 200) . Set.size) (Map.lookup Quotes target) =
      Left "Basic options allow 200 quotes"
  | feed == StreamTest && any (/= "FAKEPACA") symbols =
      Left "the test stream uses FAKEPACA"
  | otherwise = Right ()
  where
    feed = subscriptionFeed state
    target = desiredSubscriptions state
    symbols = Set.unions (Map.elems target)

-- | Replace all intent. An empty list clears it. An explicit decision
-- here releases a rejected update. Invalid selections return 'Left' under
-- the same rules as 'newSession'. Changing intent does not cancel a pending
-- command. Wait for its snapshot or refusal. After 'UpdateRejected', a
-- successful call here clears the refusal without requiring a snapshot
-- for the refused command.
setSubscriptions :: [(StreamChannel, [Text])] -> BasicSession -> Either Text BasicSession
setSubscriptions channels (Session phase pending state _) = do
  updated <- setDesiredSubscriptions channels state
  checkLimits updated
  pure (Session phase pending updated Nothing)

-- | After 'Connected', issue exactly one sensitive frame. Discard its
-- bytes after sending. The caller must enforce 'authenticationDeadline'
-- also when no messages arrive. A repeated or out-of-phase call returns
-- 'Left', as does a connection age outside [0,10) seconds, a blank key or
-- secret, or a control character in either. Local encoding cannot establish
-- whether the provider will accept the credentials.
authenticate :: NominalDiffTime -> Text -> Text -> BasicSession -> Either Text (BasicSession, Frame)
authenticate elapsed key secret (Session AwaitingAuthentication Idle state held) = do
  when (elapsed < 0 || elapsed >= authenticationDeadline) $ Left "outside authentication window"
  frame <- case streamEncoding (subscriptionFeed state) of
    MsgPackOnly -> MessagePackFrame <$> optionAuthFrame key secret
    JsonOrMsgPack -> JsonFrame . encodeAuthentication <$> mkAuthentication key secret
  pure (Session AwaitingAuthentication Authenticating state held, frame)
authenticate _ _ _ _ = Left "authentication is not due"

-- | Issue at most one delta. Nothing is due while waiting for welcome,
-- authentication, a snapshot or a decision after rejection. If a write
-- fails, call 'disconnect' before using a new connection.
nextSubscription :: BasicSession -> Either Text (Maybe (BasicSession, Frame))
nextSubscription (Session SessionReady Idle state Nothing) = case pendingSubscriptionChanges state of
  [] -> Right Nothing
  (action, changes) : _ -> do
    let feed = subscriptionFeed state
        target = desiredSubscriptions state
        expected = case action of
          Subscribe -> target
          Unsubscribe -> Map.filter (not . Set.null) $
            Map.intersectionWith Set.intersection (activeSubscriptions state) target
    frame <- case streamEncoding feed of
      MsgPackOnly -> MessagePackFrame <$> optionSubscriptionFrame feed action changes
      JsonOrMsgPack -> JsonFrame . Lazy.toStrict . encode <$> subscriptionMessage feed action changes
    pure (Just (Session SessionReady (Updating expected) state Nothing, frame))
nextSubscription _ = Right Nothing

-- | Clear the snapshot and pending command, preserving intent and any
-- unresolved refusal. Surface a gap even without a slow-reader warning.
-- A new socket needs its own welcome and authentication. No automatic retries.
disconnect :: BasicSession -> (BasicSession, SessionEvent)
disconnect (Session _ _ state held) =
  (Session AwaitingWelcome Idle (resetOnDisconnect state) held, PossibleGap)

-- | Process a complete message. A 'Left' returns no partial events or
-- updated session. Discard that connection. A 'Right' can still contain
-- 'SessionFailed'. After decoding, a lone provider error takes precedence
-- over an expired authentication deadline. Otherwise, when authentication
-- has timed out, report the terminal timeout before checking batch order,
-- even for an unexpected control or an empty decoded batch.
-- Success, subscription and error controls must each arrive alone.
-- After the timeout check, mixing a control with data or another control
-- fails the whole batch. No partial data events are returned.
receiveFrame :: NominalDiffTime -> Frame -> BasicSession
             -> Either Text (BasicSession, [SessionEvent])
receiveFrame elapsed frame session@(Session phase pending state held)
  | elapsed < 0 = Left "negative connection age"
  | SessionRejected _ <- phase = Left "session already failed"
  | otherwise = do
      batch <- first (const "invalid stream message or encoding") $
        decodeBatch (subscriptionFeed state) frame
      case batch of
        -- A late refusal still tells the caller why it must not retry.
        [Control failure@(StreamError _ _)] -> advance failure
        _ | authenticationTimedOut elapsed phase -> failed AuthenticationTimeout
        [] -> Left "empty stream batch"
        [Control control] -> advance control
        _ | phase == SessionReady -> do
              events <- traverse (deliver state) batch
              pure (session, events)
          | otherwise -> Left "expected authentication control"
  where
    failed problem = Right (Session (SessionRejected problem) Idle state held, [SessionFailed problem])
    advance (StreamError code _) = case pending of
      Updating _ | code `elem` [400,405,410,413,414] ->
        let problem = classifyProtocolError code
        in Right (Session SessionReady Idle state (Just problem), [UpdateRejected problem])
      _ -> failed (classifyProtocolError code)
    advance ack@(StreamSubscription _) = case pending of
      Updating expected -> do
        confirmed <- applySubscriptionAcknowledgment ack state
        unless (activeSubscriptions confirmed == expected) $ Left "subscription snapshot mismatch"
        pure (Session SessionReady Idle confirmed Nothing, [Acknowledged])
      _ -> Left "unexpected subscription snapshot"
    advance message = do
      next <- advanceSession phase message
      case (next, pending) of
        (AwaitingAuthentication, Idle) -> Right (Session next Idle state held, [Connected])
        (SessionReady, Authenticating) -> Right (Session next Idle state held, [Authenticated])
        _ -> Left "unexpected authentication control"

data Incoming = Control StreamMessage | Known Payload Value | Future Text Value

decodeBatch :: StreamFeed -> Frame -> Either String [Incoming]
decodeBatch feed (MessagePackFrame bytes) = map option <$> decodeOptionFrame feed bytes
  where
    option (OptionControl control) = Control control
    option (OptionUnknown tag raw) = Future tag raw
    option (OptionTradeEvent trade raw) = Known (OptionTradeData trade) raw
    option (OptionQuoteEvent quote raw) = Known (OptionQuoteData quote) raw
decodeBatch StreamNews (JsonFrame bytes) = map news <$> decodeNewsFrame bytes
  where
    news (NewsControl control) = Control control
    news (UnknownNewsEvent tag raw) = Future tag raw
    news (NewsArticleEvent article raw) = Known (Article article) raw
decodeBatch feed (JsonFrame bytes) = map market <$> decodeTypedFrame feed bytes
  where
    market (MarketControl control) = Control control
    market (UnknownMarketEvent tag raw) = Future tag raw
    market (MarketDataEvent payload raw) = Known (Market payload) raw

deliver :: SubscriptionState -> Incoming -> Either Text SessionEvent
deliver _ (Control _) = Left "control must be alone"
deliver _ (Future tag raw) = Right (UnknownEvent tag raw)
deliver state (Known payload raw) = Right (DataEvent delivery payload raw)
  where
    (channel, symbols) = selection payload
    active = Map.findWithDefault Set.empty (channelText channel) (acknowledgedSubscriptions state)
    delivery
      | Set.member "*" active || any (`Set.member` active) symbols = Matched
      | otherwise = Unsolicited

selection :: Payload -> (StreamChannel, [Text])
selection (Article article) = (News, streamingNewsSymbols article)
selection (OptionTradeData trade) = (Trades, [optionTradeSymbol trade])
selection (OptionQuoteData quote) = (Quotes, [optionQuoteSymbol quote])
selection (Market payload) = case payload of
  StockTradeEvent trade -> (Trades, [stockTradeSymbol trade])
  CryptoTradeEvent trade -> (Trades, [cryptoTradeSymbol trade])
  KalshiTradeEvent trade -> (Trades, [kalshiTradeSymbol trade])
  StockCorrectionEvent correction -> (Trades, [correctionSymbol correction])
  StockCancelErrorEvent cancel -> (Trades, [cancelSymbol cancel])
  StockQuoteEvent quote -> (Quotes, [stockQuoteSymbol quote])
  CryptoQuoteEvent quote -> (Quotes, [cryptoQuoteSymbol quote])
  KalshiQuoteEvent quote -> (Quotes, [kalshiQuoteSymbol quote])
  StockBarEvent kind bar -> (barChannel kind, [barSymbol bar])
  CryptoBarEvent kind bar -> (barChannel kind, [barSymbol bar])
  StockStatusEvent status -> (Statuses, [statusSymbol status])
  StockLuldEvent luld -> (Lulds, [luldSymbol luld])
  StockImbalanceEvent imbalance -> (Imbalances, [imbalanceSymbol imbalance])
  CryptoOrderbookEvent book -> (Orderbooks, [orderbookSymbol book])
  where
    barChannel MinuteBar = Bars
    barChannel DailyBar = DailyBars
    barChannel UpdatedBar = UpdatedBars
