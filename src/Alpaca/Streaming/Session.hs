{-# LANGUAGE OverloadedStrings #-}

-- | Pure Alpaca market-data WebSocket session helpers. No IO, clocks,
-- connection ownership, or credential lookup happens in this module.
-- The <https://github.com/black-belt-badger/alpaca-market-data-api/blob/7dc1c3338dc5e3e915bbec9d12b8ddf15122e430/examples/offline-consumer/app/Main.hs replay example>
-- demonstrates fresh authentication and acknowledgement after a disconnect.
module Alpaca.Streaming.Session
  ( Authentication
  , mkAuthentication
  , encodeAuthentication
  , SessionPhase (..)
  , ProtocolProblem (..)
  , RetryDisposition (..)
  , authenticationDeadline
  , authenticationTimedOut
  , advanceSession
  , classifyProtocolError
  , retryDisposition
  , SubscriptionState
  , subscriptionFeed
  , desiredSubscriptions
  , acknowledgedSubscriptions
  , newSubscriptionState
  , setDesiredSubscriptions
  , applySubscriptionAcknowledgment
  , activeSubscriptions
  , pendingSubscriptionChanges
  , pendingSubscriptionMessages
  , subscriptionsConverged
  , resetOnDisconnect
  ) where

import Control.Monad (unless, when)
import Data.Aeson (Value, encode, object, (.=))
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Lazy as LazyByteString
import Data.Char (isControl)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time (NominalDiffTime)

import Alpaca.Streaming.MarketData
  ( StreamChannel, StreamFeed, StreamMessage (..), SubscriptionAction (..)
  , allowedChannels, channelText, isStockStream, subscriptionMessage
  )

-- | Secrets are not printable as ordinary diagnostic values.
-- Encoded auth bytes are sensitive and must never be logged by consumers.
data Authentication = Authentication Text Text

-- | Validate the key and secret without transmitting them. Reject blank text
-- and control characters without echoing either value in the error.
mkAuthentication :: Text -> Text -> Either Text Authentication
mkAuthentication key secret
  | invalid key = Left "authentication key must be nonblank and contain no controls"
  | invalid secret = Left "authentication secret must be nonblank and contain no controls"
  | otherwise = Right (Authentication key secret)
  where
    invalid value = Text.null (Text.strip value) || Text.any isControl value

-- | Produce the wire request object, without owning transmission.
-- This emits JSON. For OPRA and indicative options use @optionAuthFrame@
-- from "Alpaca.Streaming.Options" to produce binary MessagePack.
encodeAuthentication :: Authentication -> ByteString.ByteString
encodeAuthentication (Authentication key secret) =
  LazyByteString.toStrict $ encode $ object
    [ "action" .= ("auth" :: Text)
    , "key" .= key
    , "secret" .= secret
    ]

-- | The provider requires authentication within ten seconds of connection.
-- Consumers pass their own elapsed time; Alpaca never schedules a timer.
authenticationDeadline :: NominalDiffTime
authenticationDeadline = 10

-- | Handshake progress and terminal failure state for one connection.
data SessionPhase
  = AwaitingWelcome -- ^ Wait for the connected message.
  | AwaitingAuthentication -- ^ Welcome received, awaiting authentication success.
  | SessionReady -- ^ Authentication succeeded.
  | SessionRejected ProtocolProblem -- ^ Terminal rejection during setup or an established session.
  deriving (Eq, Show)

-- | Classification of a WebSocket error code. These numbers belong to the stream
-- protocol, independently of HTTP status codes. Retain unknown codes without
-- copying potentially sensitive server text into the session state.
data ProtocolProblem
  = InvalidSyntax -- ^ Code 400. Check message syntax and symbol format.
  | NotAuthenticated -- ^ Code 401. Authentication is required.
  | InvalidCredentials -- ^ Code 402. Authentication failed.
  | AlreadyAuthenticated -- ^ Code 403. The connection is already authenticated.
  | AuthenticationTimeout -- ^ Code 404. The authentication window expired.
  | SymbolLimitExceeded -- ^ Code 405. Check symbol limits. On a limited event contract subscription, avoid wildcards.
  | ConnectionLimitExceeded -- ^ Code 406. The connection quota is exhausted.
  | SlowConsumer -- ^ Code 407. A slow reader can also disconnect without this notice.
  | InsufficientEntitlement -- ^ Code 409. Subscription does not cover the request.
  | InvalidSubscriptionAction -- ^ Code 410. Check the action and whether this feed supports the channel.
  | MsgPackRequired -- ^ Code 412. Use MessagePack for this feed.
  | OptionQuoteWildcardNotAllowed -- ^ Code 413. Select option quote symbols explicitly.
  | InvalidSubscriptionSymbol -- ^ Code 414. Documented for v3 stocks. Other sessions classify it locally if received.
  | ProviderInternalError -- ^ Code 500. Provider-side failure.
  | UnknownProtocolError Int -- ^ Keep the original number for a future or unfamiliar code.
  deriving (Eq, Show)

-- | Advice to the caller. The pure session schedules no waits or network requests.
data RetryDisposition
  = RetryWithBackoff -- ^ Consider reconnecting after a delay.
  | FixRequestOrEntitlement -- ^ Investigate the cause before retrying. This is local advice.
  | UnknownDisposition -- ^ The caller must decide how to handle the unfamiliar code.
  deriving (Eq, Show)

-- | Translate a numeric stream error while preserving unrecognized codes.
classifyProtocolError :: Int -> ProtocolProblem
classifyProtocolError code = case code of
  400 -> InvalidSyntax
  401 -> NotAuthenticated
  402 -> InvalidCredentials
  403 -> AlreadyAuthenticated
  404 -> AuthenticationTimeout
  405 -> SymbolLimitExceeded
  406 -> ConnectionLimitExceeded
  407 -> SlowConsumer
  409 -> InsufficientEntitlement
  410 -> InvalidSubscriptionAction
  412 -> MsgPackRequired
  413 -> OptionQuoteWildcardNotAllowed
  414 -> InvalidSubscriptionSymbol
  500 -> ProviderInternalError
  other -> UnknownProtocolError other

-- | A recommendation to the runtime, never an automatic retry policy.
-- Only slow consumers (407) and provider errors classified as 500 advise
-- backoff. Unknown codes leave the decision open. Other classified codes
-- map to 'FixRequestOrEntitlement' as a local precaution. Timeouts
-- and connection quotas can clear without a change of entitlement.
retryDisposition :: ProtocolProblem -> RetryDisposition
retryDisposition SlowConsumer = RetryWithBackoff
retryDisposition ProviderInternalError = RetryWithBackoff
retryDisposition (UnknownProtocolError _) = UnknownDisposition
retryDisposition _ = FixRequestOrEntitlement

-- | True when still awaiting welcome or authentication at or after the deadline.
-- Pass elapsed seconds since connection, measured on a monotonic clock.
authenticationTimedOut :: NominalDiffTime -> SessionPhase -> Bool
authenticationTimedOut elapsed phase =
  elapsed >= authenticationDeadline && case phase of
    AwaitingWelcome -> True
    AwaitingAuthentication -> True
    _ -> False

-- | Validate the order of welcome and authentication messages. Provider
-- error text is not retained in state because it may be sensitive.
-- While awaiting welcome or authentication, a provider error returns
-- 'Right' with a 'SessionRejected' phase (402 means invalid credentials).
-- Check that phase before proceeding. Unexpected messages return 'Left'.
-- This low-level phase check does not track whether authentication
-- was sent or whether the deadline expired. For both checks use
-- @receiveFrame@ from "Alpaca.Streaming.WebSocket" with elapsed time.
advanceSession :: SessionPhase -> StreamMessage -> Either Text SessionPhase
advanceSession phase message = case (phase, message) of
  (AwaitingWelcome, StreamSuccess "connected") -> Right AwaitingAuthentication
  (AwaitingAuthentication, StreamSuccess "authenticated") -> Right SessionReady
  (AwaitingWelcome, StreamError code _) ->
    Right $ SessionRejected (classifyProtocolError code)
  (AwaitingAuthentication, StreamError code _) ->
    Right $ SessionRejected (classifyProtocolError code)
  _ -> Left "unexpected message during WebSocket authentication"

-- | Desired channels are typed; acknowledgments retain provider-defined
-- keys such as corrections and cancelErrors, but do not command them.
data SubscriptionState = SubscriptionState
  { subscriptionFeed :: StreamFeed -- ^ Feed selected for this session.
  , desiredSubscriptions :: Map StreamChannel (Set Text) -- ^ Intended symbols per channel, independent of confirmations.
  , acknowledgedSubscriptions :: Map Text (Set Text) -- ^ Last complete server snapshot, including provider-defined keys.
  } deriving (Eq, Show)

-- | Start with empty acknowledgements. Validate the desired channels and symbols
-- for the given feed, returning 'Left' on an invalid selection. An empty list
-- starts without subscriptions. A reconnect must obtain fresh acknowledgements.
-- With @OverloadedStrings@ and imports of "Data.Text" (for @Text@),
-- "Alpaca.Streaming.MarketData" and "Alpaca.Streaming.Session", prepare a
-- request for two IEX symbols. No subscription has yet been confirmed.
--
-- @
-- desiredBars :: Either Text SubscriptionState
-- desiredBars = newSubscriptionState StockIex [(Bars, [\"AAPL\", \"MSFT\"])]
-- @
newSubscriptionState
  :: StreamFeed -> [(StreamChannel, [Text])] -> Either Text SubscriptionState
newSubscriptionState feed updates =
  setDesiredSubscriptions updates (SubscriptionState feed Map.empty Map.empty)

-- | Replace the desired subscriptions. An empty list requests removal
-- of all subscriptions. Nonempty input follows 'subscriptionMessage'
-- validation. The acknowledged state changes only with a snapshot or reset.
setDesiredSubscriptions
  :: [(StreamChannel, [Text])]
  -> SubscriptionState
  -> Either Text SubscriptionState
setDesiredSubscriptions channels state
  | null channels = Right state { desiredSubscriptions = Map.empty }
  | otherwise = do
      _ <- subscriptionMessage (subscriptionFeed state) Subscribe channels
      pure state { desiredSubscriptions = Map.fromList
        [(channel, Set.fromList names) | (channel, names) <- channels] }

-- | Replace the local acknowledgement with a full subscription snapshot.
-- Return 'Left' for other messages, duplicate symbols within any channel
-- or invalid nonempty known channels (see 'subscriptionMessage'). When
-- present, @corrections@ and @cancelErrors@ must each match the stock
-- trades set, or be empty for non-stock feeds. Unknown channel names are
-- retained. This operation does not compare the snapshot with the last
-- command. The Basic session makes that additional check.
applySubscriptionAcknowledgment
  :: StreamMessage -> SubscriptionState -> Either Text SubscriptionState
applySubscriptionAcknowledgment message state = case message of
  StreamSubscription snapshot -> do
    let feed = subscriptionFeed state
        known = [minBound .. maxBound]
        present = [(key, names) | key <- known, Just names <- [Map.lookup (channelText key) snapshot],
                                 not (null names)]
        sets = Set.fromList <$> snapshot
        trades = Map.findWithDefault Set.empty "trades" sets
        automatic key = case Map.lookup key sets of
          Nothing -> True
          Just names -> names == (if isStockStream feed then trades else Set.empty)
    unless (null present) $ do
      _ <- subscriptionMessage feed Subscribe present
      pure ()
    when (any (\xs -> length xs /= Set.size (Set.fromList xs)) snapshot) $
      Left "duplicate symbol in subscription snapshot"
    unless (all automatic ["corrections","cancelErrors"]) $
      Left "inconsistent automatic trade channels"
    pure state { acknowledgedSubscriptions = sets }
  _ -> Left "expected full subscription acknowledgment"

-- | Explicit acknowledged channels only, omitting empty sets. Automatic
-- and future keys remain available in 'acknowledgedSubscriptions'.
activeSubscriptions :: SubscriptionState -> Map StreamChannel (Set Text)
activeSubscriptions state = Map.fromList
  [ (channel, names)
  | channel <- allowedChannels (subscriptionFeed state)
  , Just names <- [Map.lookup (channelText channel) (acknowledgedSubscriptions state)]
  , not (Set.null names)
  ]

-- | Remove before adding. Each delta can become a JSON or binary command.
-- Wait for its full snapshot before sending the next one.
pendingSubscriptionChanges :: SubscriptionState -> [(SubscriptionAction, [(StreamChannel, [Text])])]
pendingSubscriptionChanges state =
  [ (action, changes)
  | (action, from, to) <- [(Unsubscribe, active, target), (Subscribe, target, active)]
  , let changes = [(channel, Set.toAscList names)
                  | (channel, entries) <- Map.toList from
                  , let names = Set.difference entries (Map.findWithDefault Set.empty channel to)
                  , not (Set.null names)]
  , not (null changes)
  ]
  where
    active = activeSubscriptions state
    target = desiredSubscriptions state

-- | Low-level map representation of the current reconciliation plan.
-- Even for options the result contains JSON values. Send OPRA and
-- indicative option deltas with @optionSubscriptionFrame@ from
-- "Alpaca.Streaming.Options" instead of serializing these as JSON.
pendingSubscriptionMessages :: SubscriptionState -> Either Text [Value]
pendingSubscriptionMessages state =
  traverse (uncurry (subscriptionMessage (subscriptionFeed state))) (pendingSubscriptionChanges state)

-- | Compare complete explicit sets irrespective of order or omitted empty channels.
subscriptionsConverged :: SubscriptionState -> Bool
subscriptionsConverged state = activeSubscriptions state == desiredSubscriptions state

-- | Forget the local acknowledgement map and retain the desired set.
-- This does not confirm that the server released a connection or quota.
resetOnDisconnect :: SubscriptionState -> SubscriptionState
resetOnDisconnect state = state { acknowledgedSubscriptions = Map.empty }
