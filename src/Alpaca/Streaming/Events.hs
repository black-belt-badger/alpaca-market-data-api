{-# LANGUAGE OverloadedStrings #-}

-- | Stock, crypto and event contract data layered over the JSON
-- WebSocket envelope. This module does not open a socket or own a stream.
module Alpaca.Streaming.Events
  ( TypedStreamEvent (..)
  , MarketPayload (..)
  , StockTrade (..)
  , CryptoTrade (..)
  , StockQuote (..)
  , CryptoQuote (..)
  , MarketBar (..)
  , BarKind (..)
  , StockCorrection (..)
  , StockCancelError (..)
  , StockStatus (..)
  , StockLuld (..)
  , StockImbalance (..)
  , KalshiTrade (..), KalshiQuote (..), OutcomeLevel (..)
  , BookLevel (..)
  , CryptoOrderbook (..)
  , levelDeletes
  , Orderbook, bookSymbol, bookBids, bookAsks, applyOrderbook
  , decodeTypedFrame
  , decodeTypedMessages
  ) where

import Control.Monad (unless, when)
import Data.Aeson
  ( FromJSON (..), Key, Object, Value, withObject, (.:), (.:!) )
import Data.Aeson.Types (Parser, parseEither)
import qualified Data.ByteString as ByteString
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Scientific (Scientific, isInteger)
import Data.Text (Text)
import Data.Time (UTCTime)

import Alpaca.MarketData.EventContracts (Exchange, TakerSide)
import Alpaca.MarketData.Time (timestamp)
import Alpaca.Streaming.Fields (eventSymbol, nonNegative)
import Alpaca.Streaming.MarketData
  ( StreamFeed (..), StreamMessage (..), decodeJsonFrame, isStockStream )

-- | Known payloads retain the original parsed JSON Value so any additional
-- provider fields remain accessible. This is structural, not byte-exact.
data TypedStreamEvent
  = MarketDataEvent MarketPayload Value
  | MarketControl StreamMessage
  | UnknownMarketEvent Text Value
  deriving (Eq, Show)

data MarketPayload
  = StockTradeEvent StockTrade
  | CryptoTradeEvent CryptoTrade
  | StockQuoteEvent StockQuote
  | CryptoQuoteEvent CryptoQuote
  | StockBarEvent BarKind MarketBar
  | CryptoBarEvent BarKind MarketBar
  | StockCorrectionEvent StockCorrection
  | StockCancelErrorEvent StockCancelError
  | StockStatusEvent StockStatus
  | StockLuldEvent StockLuld
  | StockImbalanceEvent StockImbalance
  | KalshiTradeEvent KalshiTrade
  | KalshiQuoteEvent KalshiQuote
  | CryptoOrderbookEvent CryptoOrderbook
  deriving (Eq, Show)

data StockTrade = StockTrade
  { stockTradeSymbol :: Text
  , stockTradeId :: Integer
  , stockTradeExchange :: Maybe Text
  , stockTradePrice :: Scientific
  , stockTradeSize :: Integer
  , stockTradeConditions :: Maybe [Text]
  , stockTradeTime :: UTCTime
  , stockTradeTape :: Maybe Text
  } deriving (Eq, Show)

instance FromJSON StockTrade where
  parseJSON = withObject "StockTrade" $ \o ->
    StockTrade <$> eventSymbol o <*> o .: "i" <*> o .:! "x"
      <*> nonNegative o "p" <*> nonNegative o "s" <*> o .:! "c"
      <*> timestamp o <*> o .:! "z"

data CryptoTrade = CryptoTrade
  { cryptoTradeSymbol :: Text
  , cryptoTradeId :: Integer
  , cryptoTradePrice :: Scientific
  , cryptoTradeSize :: Scientific
  , cryptoTradeTime :: UTCTime
  , cryptoTradeTakerSide :: Maybe Text
  } deriving (Eq, Show)

instance FromJSON CryptoTrade where
  parseJSON = withObject "CryptoTrade" $ \o ->
    CryptoTrade <$> eventSymbol o <*> o .: "i" <*> nonNegative o "p"
      <*> nonNegative o "s" <*> timestamp o <*> o .:! "tks"

data StockQuote = StockQuote
  { stockQuoteSymbol :: Text
  , stockQuoteBidExchange :: Maybe Text
  , stockQuoteBidPrice :: Scientific
  , stockQuoteBidSize :: Integer
  , stockQuoteAskExchange :: Maybe Text
  , stockQuoteAskPrice :: Scientific
  , stockQuoteAskSize :: Integer
  , stockQuoteConditions :: Maybe [Text]
  , stockQuoteTime :: UTCTime
  , stockQuoteTape :: Maybe Text
  } deriving (Eq, Show)

instance FromJSON StockQuote where
  parseJSON = withObject "StockQuote" $ \o ->
    StockQuote <$> eventSymbol o <*> o .:! "bx" <*> nonNegative o "bp"
      <*> nonNegative o "bs" <*> o .:! "ax" <*> nonNegative o "ap"
      <*> nonNegative o "as" <*> o .:! "c" <*> timestamp o <*> o .:! "z"

data CryptoQuote = CryptoQuote
  { cryptoQuoteSymbol :: Text
  , cryptoQuoteBidPrice :: Scientific
  , cryptoQuoteBidSize :: Scientific
  , cryptoQuoteAskPrice :: Scientific
  , cryptoQuoteAskSize :: Scientific
  , cryptoQuoteTime :: UTCTime
  } deriving (Eq, Show)

instance FromJSON CryptoQuote where
  parseJSON = withObject "CryptoQuote" $ \o ->
    CryptoQuote <$> eventSymbol o <*> nonNegative o "bp" <*> nonNegative o "bs"
      <*> nonNegative o "ap" <*> nonNegative o "as" <*> timestamp o

data BarKind = MinuteBar | DailyBar | UpdatedBar
  deriving (Eq, Show)

-- | Stock volume is integral in documented samples. Crypto volume can be
-- fractional despite the upstream "int" table, so Scientific preserves it.
data MarketBar = MarketBar
  { barSymbol :: Text
  , barOpen :: Scientific
  , barHigh :: Scientific
  , barLow :: Scientific
  , barClose :: Scientific
  , barVolume :: Scientific
  , barTradeCount :: Maybe Integer
  , barVwap :: Maybe Scientific
  , barTime :: UTCTime
  } deriving (Eq, Show)

instance FromJSON MarketBar where
  parseJSON = withObject "MarketBar" $ \o -> do
    count <- o .:! "n"
    vwap <- o .:! "vw"
    when (maybe False (< 0) count) $ fail "negative trade count"
    when (maybe False (< 0) vwap) $ fail "negative volume-weighted price"
    MarketBar <$> eventSymbol o <*> nonNegative o "o" <*> nonNegative o "h"
      <*> nonNegative o "l" <*> nonNegative o "c" <*> nonNegative o "v"
      <*> pure count <*> pure vwap <*> timestamp o

data StockCorrection = StockCorrection
  { correctionSymbol :: Text
  , correctionOriginalId :: Integer
  , correctionOriginalPrice :: Scientific
  , correctionOriginalSize :: Integer
  , correctionOriginalConditions :: [Text]
  , correctionCorrectedId :: Integer
  , correctionCorrectedPrice :: Scientific
  , correctionCorrectedSize :: Integer
  , correctionCorrectedConditions :: [Text]
  , correctionTime :: UTCTime
  , correctionExchange :: Maybe Text
  , correctionTape :: Maybe Text
  } deriving (Eq, Show)

instance FromJSON StockCorrection where
  parseJSON = withObject "StockCorrection" $ \o ->
    StockCorrection <$> eventSymbol o <*> o .: "oi" <*> nonNegative o "op"
      <*> nonNegative o "os" <*> o .: "oc" <*> o .: "ci"
      <*> nonNegative o "cp" <*> nonNegative o "cs" <*> o .: "cc"
      <*> timestamp o <*> o .:! "x" <*> o .:! "z"

-- | Automatic with stock trades. The action is @C@ for cancellation
-- or @E@ for a trade error.
data StockCancelError = StockCancelError
  { cancelSymbol :: Text
  , cancelTradeId :: Integer
  , cancelPrice :: Scientific
  , cancelSize :: Integer
  , cancelAction :: Text
  , cancelTime :: UTCTime
  , cancelExchange :: Maybe Text
  , cancelTape :: Maybe Text
  } deriving (Eq, Show)

instance FromJSON StockCancelError where
  parseJSON = withObject "StockCancelError" $ \o -> do
    action <- o .: "a"
    unless (action == "C" || action == "E") $ fail "unknown trade cancel/error action"
    StockCancelError <$> eventSymbol o <*> o .: "i"
      <*> nonNegative o "p" <*> nonNegative o "s" <*> pure action
      <*> timestamp o <*> o .:! "x" <*> o .:! "z"

data StockStatus = StockStatus
  { statusSymbol :: Text
  , statusCode :: Text
  , statusMessage :: Maybe Text
  , statusReasonCode :: Maybe Text
  , statusReasonMessage :: Maybe Text
  , statusTime :: UTCTime
  , statusTape :: Maybe Text
  } deriving (Eq, Show)

instance FromJSON StockStatus where
  parseJSON = withObject "StockStatus" $ \o ->
    StockStatus <$> eventSymbol o <*> o .: "sc" <*> o .:! "sm"
      <*> o .:! "rc" <*> o .:! "rm" <*> timestamp o
      <*> o .:! "z"

data StockLuld = StockLuld
  { luldSymbol :: Text
  , luldUpper :: Scientific
  , luldLower :: Scientific
  , luldIndicator :: Text
  , luldTime :: UTCTime
  , luldTape :: Maybe Text
  } deriving (Eq, Show)

instance FromJSON StockLuld where
  parseJSON = withObject "StockLuld" $ \o ->
    StockLuld <$> eventSymbol o <*> nonNegative o "u" <*> nonNegative o "d"
      <*> o .: "i" <*> timestamp o <*> o .:! "z"

-- | An explicit stock order imbalance, independent of trading status.
data StockImbalance = StockImbalance
  { imbalanceSymbol :: Text
  , imbalancePrice :: Scientific
  , imbalanceTape :: Text
  , imbalanceTime :: UTCTime
  } deriving (Eq, Show)

instance FromJSON StockImbalance where
  parseJSON = withObject "StockImbalance" $ \o ->
    StockImbalance <$> eventSymbol o <*> nonNegative o "p" <*> o .: "z" <*> timestamp o

-- | A contract trade always quotes the YES price, even for a NO taker.
-- Unlike the REST contract, stream prices and sizes are numbers.
data KalshiTrade = KalshiTrade
  { kalshiTradeSymbol :: Text
  , kalshiTradeTime :: UTCTime
  , kalshiTradeExchange :: Exchange
  , kalshiYesPrice :: Scientific
  , kalshiTradeSize :: Scientific
  , kalshiTakerSide :: TakerSide
  } deriving (Eq, Show)

instance FromJSON KalshiTrade where
  parseJSON = withObject "KalshiTrade" $ \o -> do
    price <- o .: "p"
    size <- o .: "s"
    when (price <= 0 || price >= 1 || size <= 0) $ fail "invalid contract trade"
    KalshiTrade <$> eventSymbol o <*> timestamp o <*> o .: "x"
      <*> pure price <*> pure size <*> o .: "tks"

-- | Both values are zero for an absent order. Never infer an opposite
-- level from this one.
data OutcomeLevel = OutcomeLevel
  { outcomePrice :: Scientific
  , outcomeSize :: Scientific
  } deriving (Eq, Show)

outcome :: Object -> Key -> Key -> Parser OutcomeLevel
outcome o priceKey sizeKey = do
  price <- nonNegative o priceKey
  size <- nonNegative o sizeKey
  when (price >= 1 || (price == 0) /= (size == 0)) $ fail "invalid contract quote level"
  pure (OutcomeLevel price size)

-- | Full top of book. Symbols are opaque, case-sensitive identifiers.
data KalshiQuote = KalshiQuote
  { kalshiQuoteSymbol :: Text
  , kalshiQuoteTime :: UTCTime
  , kalshiQuoteExchange :: Exchange
  , kalshiYesBid :: OutcomeLevel
  , kalshiYesAsk :: OutcomeLevel
  , kalshiNoBid :: OutcomeLevel
  , kalshiNoAsk :: OutcomeLevel
  } deriving (Eq, Show)

instance FromJSON KalshiQuote where
  parseJSON = withObject "KalshiQuote" $ \o ->
    KalshiQuote <$> eventSymbol o <*> timestamp o <*> o .: "x"
      <*> outcome o "ybp" "ybs" <*> outcome o "yap" "yas"
      <*> outcome o "nbp" "nbs" <*> outcome o "nap" "nas"

data BookLevel = BookLevel
  { levelPrice :: Scientific
  , levelSize :: Scientific
  } deriving (Eq, Show)

instance FromJSON BookLevel where
  parseJSON = withObject "BookLevel" $ \o ->
    BookLevel <$> nonNegative o "p" <*> nonNegative o "s"

-- | Zero size is a deletion. Negative size is not interpreted as a delete.
levelDeletes :: BookLevel -> Bool
levelDeletes level = levelSize level == 0

data CryptoOrderbook = CryptoOrderbook
  { orderbookSymbol :: Text
  , orderbookTime :: UTCTime
  , orderbookBids :: [BookLevel]
  , orderbookAsks :: [BookLevel]
  , orderbookReset :: Maybe Bool
  } deriving (Eq, Show)

instance FromJSON CryptoOrderbook where
  parseJSON = withObject "CryptoOrderbook" $ \o ->
    CryptoOrderbook <$> eventSymbol o <*> timestamp o
      <*> o .: "b" <*> o .: "a" <*> o .:! "r"

-- | One symbol on one crypto feed. Discard the book on a gap.
data Orderbook = Orderbook
  { bookSymbol :: Text
  , bookBids :: Map Scientific Scientific
  , bookAsks :: Map Scientific Scientific
  } deriving (Eq, Show)

-- | Start with 'Nothing' and wait for a reset. Apply in wire order.
-- A quantity replaces the previous quantity at that price.
applyOrderbook :: Maybe Orderbook -> CryptoOrderbook -> Either Text Orderbook
applyOrderbook previous update = do
  let symbol = orderbookSymbol update
      invalid level = levelSize level < 0 || levelPrice level < 0
  when (any invalid (orderbookBids update) || any invalid (orderbookAsks update)) $
    Left "negative order book level"
  when (maybe False ((/= symbol) . bookSymbol) previous) $ Left "order book symbol mismatch"
  book <- if orderbookReset update == Just True
    then Right (Orderbook symbol Map.empty Map.empty)
    else maybe (Left "order book needs a fresh reset") Right previous
  pure $ Orderbook symbol
    (foldl' apply (bookBids book) (orderbookBids update))
    (foldl' apply (bookAsks book) (orderbookAsks update))
  where
    apply levels level
      | levelDeletes level = Map.delete (levelPrice level) levels
      | otherwise = Map.insert (levelPrice level) (levelSize level) levels

-- | Decode a JSON frame into typed data without touching network transport.
-- Options use MsgPack-only frames and must be handled by their own decoder.
decodeTypedFrame
  :: StreamFeed -> ByteString.ByteString -> Either String [TypedStreamEvent]
decodeTypedFrame feed bytes
  | isOptionFeed feed = Left "options streaming requires MsgPack binary frames"
  | otherwise = decodeJsonFrame bytes >>= decodeTypedMessages feed

-- | Also accepts the already-decoded envelope from MarketData.
decodeTypedMessages :: StreamFeed -> [StreamMessage] -> Either String [TypedStreamEvent]
decodeTypedMessages feed
  | isOptionFeed feed = const $ Left "options streaming requires MsgPack binary frames"
  | otherwise = traverse (typedEvent feed)

typedEvent :: StreamFeed -> StreamMessage -> Either String TypedStreamEvent
typedEvent feed message = case message of
  StreamData tag value -> do
    actualTag <- parseEither (withObject "StreamData" (.: "T")) value
    if tag /= actualTag
      then Left "stream envelope type does not match the JSON T field"
      else route tag value
  other -> Right (MarketControl other)
  where
    route tag value
      | feed == StreamKalshi && tag == "t" = typed KalshiTradeEvent value
      | feed == StreamKalshi && tag == "q" = typed KalshiQuoteEvent value
      | isStockStream feed = stockEvent tag value
      | isCryptoFeed feed = cryptoEvent tag value
      | otherwise = Right (UnknownMarketEvent tag value)

stockEvent :: Text -> Value -> Either String TypedStreamEvent
stockEvent tag value = case tag of
  "t" -> typed StockTradeEvent value
  "q" -> typed StockQuoteEvent value
  "b" -> stockBar MinuteBar value
  "d" -> stockBar DailyBar value
  "u" -> stockBar UpdatedBar value
  "c" -> typed StockCorrectionEvent value
  "x" -> typed StockCancelErrorEvent value
  "s" -> typed StockStatusEvent value
  "l" -> typed StockLuldEvent value
  "i" -> typed StockImbalanceEvent value
  _ -> Right (UnknownMarketEvent tag value)

stockBar :: BarKind -> Value -> Either String TypedStreamEvent
stockBar kind value = do
  bar <- parseEither parseJSON value
  unless (isInteger (barVolume bar)) $ Left "fractional stock volume"
  pure (MarketDataEvent (StockBarEvent kind bar) value)

cryptoEvent :: Text -> Value -> Either String TypedStreamEvent
cryptoEvent tag value = case tag of
  "t" -> typed CryptoTradeEvent value
  "q" -> typed CryptoQuoteEvent value
  "b" -> typed (CryptoBarEvent MinuteBar) value
  "d" -> typed (CryptoBarEvent DailyBar) value
  "u" -> typed (CryptoBarEvent UpdatedBar) value
  "o" -> typed CryptoOrderbookEvent value
  _ -> Right (UnknownMarketEvent tag value)

typed :: FromJSON a => (a -> MarketPayload) -> Value -> Either String TypedStreamEvent
typed constructor value =
  (\result -> MarketDataEvent (constructor result) value) <$> parseEither parseJSON value

isCryptoFeed :: StreamFeed -> Bool
isCryptoFeed feed = case feed of
  CryptoUs -> True
  CryptoUs1 -> True
  CryptoEu1 -> True
  _ -> False

isOptionFeed :: StreamFeed -> Bool
isOptionFeed OptionOpra = True
isOptionFeed OptionIndicative = True
isOptionFeed _ = False
