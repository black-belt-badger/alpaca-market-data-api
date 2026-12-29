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
import Data.Aeson.Types (Parser, parseEither)
import Data.Aeson.Decoding (toEitherValue)
import Data.Aeson.Decoding.ByteString (bsToTokens)
import Data.Aeson.Decoding.Tokens (Tokens (..), TkArray (..), TkRecord (..))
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

data StreamEnvironment = Production | Sandbox deriving (Eq, Show)

-- | Feed names are versioned: stocks, crypto, option and news paths
-- do not share one universal version.
data StreamFeed
  = StockSip | StockIex | StockDelayedSip | StockBoats | StockOvernight
  | CryptoUs | CryptoUs1 | CryptoEu1
  | OptionOpra | OptionIndicative
  | StreamNews | StreamKalshi | StreamTest
  deriving (Eq, Show)

-- | Observed Basic paths. A supported wire contract does not establish
-- account rights to a particular channel. 'StreamTest' is separate.
basicProductionFeeds :: [StreamFeed]
basicProductionFeeds =
  [ StockIex, StockDelayedSip, StockOvernight, CryptoUs, CryptoUs1, CryptoEu1
  , OptionIndicative, StreamNews, StreamKalshi
  ]

data StreamEncoding = JsonOrMsgPack | MsgPackOnly
  deriving (Eq, Show)

streamEncoding :: StreamFeed -> StreamEncoding
streamEncoding OptionOpra = MsgPackOnly
streamEncoding OptionIndicative = MsgPackOnly
streamEncoding _ = JsonOrMsgPack

-- | The publicly documented always-on test stream has a production host.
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
  = Trades | Quotes | Bars | UpdatedBars | DailyBars
  | Statuses | Lulds | Orderbooks | News | Imbalances
  deriving (Eq, Ord, Show, Enum, Bounded)

data SubscriptionAction = Subscribe | Unsubscribe deriving (Eq, Show)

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
-- when the wire format requires MessagePack. Account limits depend on
-- the whole desired set and are checked by the Basic session.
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
  = StreamSuccess Text
  | StreamError Int Text
  | StreamSubscription (Map Text [Text])
  | StreamData Text Value
  deriving (Eq, Show)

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
-- mixed batches. Use the Basic session for control sequencing and framing.
decodeJsonFrame :: BS.ByteString -> Either String [StreamMessage]
decodeJsonFrame bytes = do
  checkExponents bytes
  let tokens = bsToTokens bytes
  rest <- uniqueKeys tokens
  if BS.all (`elem` [9,10,13,32]) rest
    then toEitherValue tokens >>= parseEither parseJSON . fst
    else Left "trailing bytes after JSON frame"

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

-- Aeson's Value has already collapsed duplicate keys. Check decoded keys
-- before that conversion so contradictory tags or snapshots cannot pass.
uniqueKeys :: Tokens k String -> Either String k
uniqueKeys tokens = case tokens of
  TkErr e -> Left e
  TkLit _ k -> Right k
  TkNumber _ k -> Right k
  TkText _ k -> Right k
  TkArrayOpen items -> array items
  TkRecordOpen fields -> record Set.empty fields
  where
    array (TkArrayErr e) = Left e
    array (TkArrayEnd k) = Right k
    array (TkItem item) = uniqueKeys item >>= array
    record _ (TkRecordErr e) = Left e
    record _ (TkRecordEnd k) = Right k
    record seen (TkPair key item)
      | Set.member key seen = Left "duplicate JSON object key"
      | otherwise = uniqueKeys item >>= record (Set.insert key seen)
