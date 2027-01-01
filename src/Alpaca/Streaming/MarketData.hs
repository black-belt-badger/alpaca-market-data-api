{-# LANGUAGE OverloadedStrings #-}

-- | Pure descriptions and JSON message contracts for Alpaca market-data
-- WebSocket streams. See "Alpaca.Streaming.WebSocket" for a Basic session
-- that selects the frame format and enforces the subscription budgets.
module Alpaca.Streaming.MarketData
  ( StreamEnvironment (..)
  , StreamFeed (..)
  , StreamEncoding (..)
  , StreamChannel (..)
  , SubscriptionAction (..)
  , StreamMessage (..)
  , streamUrl
  , basicProductionFeeds
  , streamEncoding
  , subscriptionMessage
  , channelText
  , allowedChannels
  , isStockStream
  , decodeJsonFrame
  ) where

import Data.Aeson
  ( FromJSON (..), Value (..), object, withObject
  , (.:), (.=)
  )
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Aeson.Types (Parser)
import Alpaca.Json (decodeUniqueJson)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as Bytes
import Data.Char (isControl, isSpace)
import Data.List (nub)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import Alpaca.Streaming.Fields (invalidSymbol)

-- | WebSocket host selection. Sandbox access depends on the account.
data StreamEnvironment
  = Production -- ^ Use the production stream host.
  | Sandbox -- ^ Use the sandbox stream host where available.
  deriving (Eq, Show)

-- | Feed names are versioned: stocks, crypto, option and news paths
-- do not share one universal version.
data StreamFeed
  = StockSip -- ^ Real-time consolidated stocks, subject to entitlement.
  | StockIex -- ^ Stock updates from IEX.
  | StockDelayedSip -- ^ Consolidated stocks with a 15-minute delay.
  | StockBoats -- ^ Direct Blue Ocean ATS stream, subject to entitlement.
  | StockOvernight -- ^ Derived overnight stock feed.
  | CryptoUs -- ^ Crypto stream at @us@.
  | CryptoUs1 -- ^ Crypto stream at @us-1@.
  | CryptoEu1 -- ^ Crypto stream at @eu-1@.
  | OptionOpra -- ^ Official options feed requiring entitlement.
  | OptionIndicative -- ^ Indicative option stream using MessagePack.
  | StreamNews -- ^ Real-time news articles and revisions.
  | StreamKalshi -- ^ Kalshi contract quotes and trades.
  | StreamTest -- ^ Synthetic test stream for FAKEPACA.
  deriving (Eq, Show)

-- | Observed Basic paths. A supported wire contract does not establish
-- account rights to a particular channel. 'StreamTest' is separate.
basicProductionFeeds :: [StreamFeed]
basicProductionFeeds =
  [ StockIex, StockDelayedSip, StockOvernight, CryptoUs, CryptoUs1, CryptoEu1
  , OptionIndicative, StreamNews, StreamKalshi
  ]

-- | Wire formats offered by the feed. Supply each batch as one
-- complete, reassembled WebSocket message.
-- The Basic session in "Alpaca.Streaming.WebSocket" selects JSON when
-- available and decodes binary frames only for options.
data StreamEncoding
  = JsonOrMsgPack -- ^ JSON text or binary MessagePack.
  | MsgPackOnly -- ^ Binary MessagePack required.
  deriving (Eq, Show)

-- | Describe the provider formats. Use the Basic session’s @contentType@ for its choice.
streamEncoding :: StreamFeed -> StreamEncoding
streamEncoding OptionOpra = MsgPackOnly
streamEncoding OptionIndicative = MsgPackOnly
streamEncoding _ = JsonOrMsgPack

-- | Build the stream URL. 'Sandbox' rejects both 'StreamTest' and
-- 'StreamKalshi'. A URL alone does not establish access to a feed.
streamUrl :: StreamEnvironment -> StreamFeed -> Either Text Text
streamUrl Sandbox StreamTest = Left "test stream has no documented sandbox URL"
streamUrl Sandbox StreamKalshi = Left "event contracts have no Market Data sandbox stream"
streamUrl environment feed =
  Right $ prefix <> Text.intercalate "/" (streamPath feed)
  where
    prefix = case environment of
      Production -> "wss://stream.data.alpaca.markets/"
      Sandbox -> "wss://stream.data.sandbox.alpaca.markets/"

streamPath :: StreamFeed -> [Text]
streamPath StockSip = ["v2", "sip"]
streamPath StockIex = ["v2", "iex"]
streamPath StockDelayedSip = ["v2", "delayed_sip"]
streamPath StockBoats = ["v1beta1", "boats"]
streamPath StockOvernight = ["v1beta1", "overnight"]
streamPath CryptoUs = ["v1beta3", "crypto", "us"]
streamPath CryptoUs1 = ["v1beta3", "crypto", "us-1"]
streamPath CryptoEu1 = ["v1beta3", "crypto", "eu-1"]
streamPath OptionOpra = ["v1beta1", "opra"]
streamPath OptionIndicative = ["v1beta1", "indicative"]
streamPath StreamNews = ["v1beta1", "news"]
streamPath StreamKalshi = ["v1", "event_contracts", "kalshi"]
streamPath StreamTest = ["v2", "test"]

-- | Corrections and trade cancels are automatically included when subscribed
-- to stock trades; they are intentionally not independent subscription actions.
data StreamChannel
  = Trades -- ^ Individual executions.
  | Quotes -- ^ Bid and ask updates.
  | Bars -- ^ Minute aggregates.
  | UpdatedBars -- ^ Revisions of prior minute bars.
  | DailyBars -- ^ Daily aggregates.
  | Statuses -- ^ Changes in trading status.
  | Lulds -- ^ Limit-up and limit-down price bands.
  | Orderbooks -- ^ Crypto order book snapshots and updates.
  | News -- ^ Article updates for the requested selection.
  | Imbalances -- ^ Order imbalance notifications.
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | Add or remove channels and symbols on an authenticated session.
data SubscriptionAction
  = Subscribe -- ^ Add the selected symbols.
  | Unsubscribe -- ^ Remove the selected symbols.
  deriving (Eq, Show)

-- | Exact channel key for the subscription object.
channelText :: StreamChannel -> Text
channelText Trades = "trades"
channelText Quotes = "quotes"
channelText Bars = "bars"
channelText UpdatedBars = "updatedBars"
channelText DailyBars = "dailyBars"
channelText Statuses = "statuses"
channelText Lulds = "lulds"
channelText Orderbooks = "orderbooks"
channelText News = "news"
channelText Imbalances = "imbalances"

-- | Stock protocols, including the stock-shaped test feed.
isStockStream :: StreamFeed -> Bool
isStockStream feed = feed `elem` [StockSip, StockIex, StockDelayedSip, StockBoats, StockOvernight, StreamTest]

-- | Explicit subscriptions. The provider can still refuse a request.
allowedChannels :: StreamFeed -> [StreamChannel]
allowedChannels feed = case feed of
  StockSip -> stock
  StockIex -> stock
  StockDelayedSip -> stock
  StockBoats -> stock
  StockOvernight -> stock
  CryptoUs -> crypto
  CryptoUs1 -> crypto
  CryptoEu1 -> crypto
  OptionOpra -> [Trades, Quotes]
  OptionIndicative -> [Trades, Quotes]
  StreamNews -> [News]
  StreamKalshi -> [Trades, Quotes]
  StreamTest -> [Trades, Quotes, Bars]
  where
    stock = [Trades, Quotes, Bars, UpdatedBars, DailyBars, Statuses, Lulds, Imbalances]
    crypto = [Trades, Quotes, Bars, UpdatedBars, DailyBars, Orderbooks]

-- | Construct one plan-independent command. It describes a map, even
-- when the wire format requires MessagePack. Supply at least one supported
-- channel, each at most once, with a nonempty list of distinct symbols.
-- Empty symbols, spaces or other whitespace, control characters and commas
-- fail validation. A wildcard must stand alone in its channel and is
-- forbidden for option quotes. Invalid requests return 'Left'.
-- The Basic session separately applies
-- fixed local rules to the full desired set (30 distinct explicit stock
-- symbols, 200 indicative option quotes, only @FAKEPACA@ on the test feed). It cannot inspect account quotas or entitlements.
-- A lone wildcard on Kalshi can pass local validation. The provider
-- rejects it with code 405 when the subscription has a symbol limit.
-- Choose explicit contract symbols.
-- Kalshi stream symbols use uppercase letters, digits, dashes and
-- periods. Local checks do not enforce this full provider grammar.
-- For example, lowercase can pass locally and receive stream code 400.
subscriptionMessage
  :: StreamFeed -> SubscriptionAction -> [(StreamChannel, [Text])]
  -> Either Text Value
subscriptionMessage feed action channels
  | null channels = Left "at least one subscription channel is required"
  | length keys /= length (nub keys) = Left "duplicate subscription channel"
  | any (\(channel, _) -> channel `notElem` allowedChannels feed) channels =
      Left "channel is not supported by this feed"
  | any (null . snd) channels = Left "subscription symbols must not be empty"
  | any (any invalidSymbol . snd) channels = Left "invalid subscription symbol"
  | any (hasDuplicates . snd) channels = Left "duplicate subscription symbol"
  | streamEncoding feed == MsgPackOnly && any invalidOptionQuotes channels =
      Left "option quote subscriptions cannot use wildcard"
  | any (mixedWildcard . snd) channels = Left "wildcard must be the only symbol in a channel"
  | otherwise = Right $ object $
      ("action" .= actionText action) :
      [Key.fromText (channelText channel) .= symbols | (channel, symbols) <- channels]
  where
    keys = map fst channels
    hasDuplicates names = length names /= Set.size (Set.fromList names)
    mixedWildcard names = "*" `elem` names && length names > 1
    invalidOptionQuotes (Quotes, symbols) = "*" `elem` symbols
    invalidOptionQuotes _ = False
    actionText Subscribe = ("subscribe" :: Text)
    actionText Unsubscribe = "unsubscribe"

-- | Control messages have typed fields. Data retain the entire object
-- for feed-specific decoding. Treat error text as sensitive.
data StreamMessage
  = StreamSuccess Text -- ^ Provider success message for the current phase.
  | StreamError Int Text -- ^ Protocol code and potentially sensitive message.
  | StreamSubscription (Map Text [Text]) -- ^ Full subscription snapshot keyed by channel.
  | StreamData Text Value -- ^ Message tag and parsed payload for feed-specific decoding.
  deriving (Eq, Show)

-- | Separate protocol messages from data for the feed-specific decoders.
instance FromJSON StreamMessage where
  parseJSON = withObject "StreamMessage" $ \o -> do
    messageType <- o .: "T" :: Parser Text
    if Text.null messageType || Text.any (\c -> isControl c || isSpace c) messageType
      then fail "invalid message type"
      else case messageType of
        "success" -> StreamSuccess <$> o .: "msg"
        "error" -> StreamError <$> o .: "code" <*> o .: "msg"
        "subscription" -> do
          let fields = KeyMap.delete "T" o
          typed <- traverse parseJSON fields
          pure $ StreamSubscription $ Map.fromList
            [(Key.toText key, value) | (key, value) <- KeyMap.toList typed]
        _ -> pure (StreamData messageType (Object o))

-- | Parse a complete JSON array. This low-level replay decoder permits
-- mixed batches. Reassemble WebSocket messages in the transport.
-- Use the Basic session to check control sequencing. Invalid JSON, duplicate
-- object keys, numeric exponent magnitudes above 10,000 and malformed
-- message envelopes return 'Left'. This does not validate typed data rows.
decodeJsonFrame :: BS.ByteString -> Either String [StreamMessage]
decodeJsonFrame bytes = do
  checkExponents bytes
  decodeUniqueJson bytes

-- Aeson 2.2 accumulates a JSON exponent into an Int before producing
-- tokens. Bound the magnitude on the wire so it cannot silently wrap.
-- Only inspect unquoted bytes. Leave JSON syntax validation to Aeson.
checkExponents :: BS.ByteString -> Either String ()
checkExponents = outside
  where
    outside input = case Bytes.uncons (Bytes.dropWhile ordinary input) of
      Nothing -> Right ()
      Just ('"', rest) -> quoted rest
      Just (_, rest) ->
        let unsigned = case Bytes.uncons rest of
              Just (sign, digits) | sign == '+' || sign == '-' -> digits
              _ -> rest
            significant = Bytes.dropWhile (== '0') unsigned
        in case Bytes.readInt (Bytes.take 6 significant) of
          Just (n, _) | n > 10000 -> Left "JSON exponent exceeds 10000"
          _ -> outside significant
    ordinary c = c /= '"' && c /= 'e' && c /= 'E'
    quoted input = case Bytes.uncons (Bytes.dropWhile (\c -> c /= '"' && c /= '\\') input) of
      Nothing -> Right ()
      Just ('"', rest) -> outside rest
      Just (_, rest) -> quoted (BS.drop 1 rest)
