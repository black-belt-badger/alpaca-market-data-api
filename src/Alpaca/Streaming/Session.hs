{-# LANGUAGE OverloadedStrings #-}

-- | Pure Alpaca market-data WebSocket session helpers. No IO, clocks,
-- connection ownership, or credential lookup happens in this module.
-- The <https://github.com/black-belt-badger/alpaca-market-data-api/blob/main/examples/offline-consumer/app/Main.hs replay example>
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

mkAuthentication :: Text -> Text -> Either Text Authentication
mkAuthentication key secret
  | invalid key = Left "authentication key must be nonblank and contain no controls"
  | invalid secret = Left "authentication secret must be nonblank and contain no controls"
  | otherwise = Right (Authentication key secret)
  where
    invalid value = Text.null (Text.strip value) || Text.any isControl value

-- | Produce the wire request object, without owning transmission.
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

data SessionPhase
  = AwaitingWelcome
  | AwaitingAuthentication
  | SessionReady
  | SessionRejected ProtocolProblem
  deriving (Eq, Show)

data ProtocolProblem
  = InvalidSyntax
  | NotAuthenticated
  | InvalidCredentials
  | AlreadyAuthenticated
  | AuthenticationTimeout
  | SymbolLimitExceeded
  | ConnectionLimitExceeded
  | SlowConsumer
  | InsufficientEntitlement
  | InvalidSubscriptionAction
  | MsgPackRequired
  | OptionQuoteWildcardNotAllowed
  | InvalidSubscriptionSymbol
  | ProviderInternalError
  | UnknownProtocolError Int
  deriving (Eq, Show)

data RetryDisposition
  = RetryWithBackoff
  | FixRequestOrEntitlement
  | UnknownDisposition
  deriving (Eq, Show)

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
retryDisposition :: ProtocolProblem -> RetryDisposition
retryDisposition SlowConsumer = RetryWithBackoff
retryDisposition ProviderInternalError = RetryWithBackoff
retryDisposition (UnknownProtocolError _) = UnknownDisposition
retryDisposition _ = FixRequestOrEntitlement

authenticationTimedOut :: NominalDiffTime -> SessionPhase -> Bool
authenticationTimedOut elapsed phase =
  elapsed >= authenticationDeadline && case phase of
    AwaitingWelcome -> True
    AwaitingAuthentication -> True
    _ -> False

-- | Validate the order of welcome and authentication messages. Provider
-- error text is not retained in state because it may be sensitive.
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
  { subscriptionFeed :: StreamFeed
  , desiredSubscriptions :: Map StreamChannel (Set Text)
  , acknowledgedSubscriptions :: Map Text (Set Text)
  } deriving (Eq, Show)

newSubscriptionState
  :: StreamFeed -> [(StreamChannel, [Text])] -> Either Text SubscriptionState
newSubscriptionState feed updates =
  setDesiredSubscriptions updates (SubscriptionState feed Map.empty Map.empty)

-- | Replace the desired subscriptions. An empty set means unsubscribe all.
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

-- | Acknowledgments are complete snapshots, not incremental deltas.
-- Applying an error or data message does not overwrite the previous state.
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
pendingSubscriptionMessages :: SubscriptionState -> Either Text [Value]
pendingSubscriptionMessages state =
  traverse (uncurry (subscriptionMessage (subscriptionFeed state))) (pendingSubscriptionChanges state)

-- | Compare complete explicit sets irrespective of order or omitted empty channels.
subscriptionsConverged :: SubscriptionState -> Bool
subscriptionsConverged state = activeSubscriptions state == desiredSubscriptions state

-- | Disconnection loses the provider's active state, not consumer intent.
resetOnDisconnect :: SubscriptionState -> SubscriptionState
resetOnDisconnect state = state { acknowledgedSubscriptions = Map.empty }
