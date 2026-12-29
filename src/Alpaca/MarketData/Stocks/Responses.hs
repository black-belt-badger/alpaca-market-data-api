{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE OverloadedStrings #-}

-- | US stock v2 REST responses, also exported by "Alpaca.MarketData.Stocks".
-- Stock conditions are arrays, share counts are integral and prices retain
-- decimal precision. "Alpaca.MarketData.Common" supplies the original
-- multi-asset page types.
module Alpaca.MarketData.Stocks.Responses
  ( StockBar (..), StockTrade (..), TradeUpdate (..), StockQuote (..)
  , Auction (..), DailyAuctions (..)
  , StockPage (..), SingleStockPage (..), LatestStocks (..), LatestStock (..)
  , StockSnapshot (..), StockSnapshots (..)
  , StockConditions (..), StockExchanges (..)
  ) where

import Control.Monad (when)
import Data.Aeson (FromJSON (..), Key, Object, Value (Object), withObject, withText, (.:), (.:!))
import Data.Aeson.Types (Parser, parseMaybe)
import Data.Int (Int64)
import Data.Map.Strict (Map)
import Data.Scientific (Scientific)
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time (Day, UTCTime)
import Data.Word (Word32, Word64)
import Alpaca.MarketData.Time (parseDay, timestamp)
import Alpaca.Models (PageToken (..))

-- | The timestamp denotes the beginning of the interval.
data StockBar = StockBar
  { stockBarTime :: UTCTime
  , stockBarOpen :: Scientific
  , stockBarHigh :: Scientific
  , stockBarLow :: Scientific
  , stockBarClose :: Scientific
  , stockBarVolume :: Int64
  , stockBarTradeCount :: Int64
  , stockBarVwap :: Scientific
  } deriving (Eq, Show)

instance FromJSON StockBar where
  parseJSON = withObject "StockBar" $ \o ->
    StockBar <$> timestamp o <*> o .: "o" <*> o .: "h" <*> o .: "l"
             <*> o .: "c" <*> o .: "v" <*> o .: "n" <*> o .: "vw"

-- | 'Incorrect' marks the invalidated print, 'Corrected' its replacement.
-- Do not interpret a future update code as an unmodified trade.
data TradeUpdate = Canceled | Incorrect | Corrected | UnknownUpdate Text
  deriving (Eq, Show)

instance FromJSON TradeUpdate where
  parseJSON = withText "TradeUpdate" $ \value -> pure $ case value of
    "canceled" -> Canceled
    "incorrect" -> Incorrect
    "corrected" -> Corrected
    _ -> UnknownUpdate value

-- | A print with ordered condition flags and optional reporting and update codes.
data StockTrade = StockTrade
  { stockTradeTime :: UTCTime
  , stockTradeId :: Word64
  , stockTradeExchange :: Text
  , stockTradePrice :: Scientific
  , stockTradeSize :: Word32
  , stockTradeConditions :: [Text]
  , stockTradeTape :: Text
  , stockTradeFacility :: Maybe Char -- ^ A single space is a valid facility.
  , stockTradeUpdate :: Maybe TradeUpdate
  } deriving (Eq, Show)

instance FromJSON StockTrade where
  parseJSON = withObject "StockTrade" $ \o ->
    StockTrade <$> timestamp o <*> o .: "i" <*> o .: "x" <*> o .: "p"
               <*> o .: "s" <*> o .: "c" <*> o .: "z" <*> o .:! "f" <*> o .:! "u"

-- | A zero price can mean no active order. Two condition codes are in
-- bid, ask order. A single code applies to both sides.
data StockQuote = StockQuote
  { stockQuoteTime :: UTCTime
  , stockQuoteBidExchange :: Text
  , stockQuoteBidPrice :: Scientific
  , stockQuoteBidSize :: Word32
  , stockQuoteAskExchange :: Text
  , stockQuoteAskPrice :: Scientific
  , stockQuoteAskSize :: Word32
  , stockQuoteConditions :: [Text]
  , stockQuoteTape :: Text
  } deriving (Eq, Show)

instance FromJSON StockQuote where
  parseJSON = withObject "StockQuote" $ \o ->
    StockQuote <$> timestamp o <*> o .: "bx" <*> o .: "bp" <*> o .: "bs"
               <*> o .: "ax" <*> o .: "ap" <*> o .: "as" <*> o .: "c" <*> o .: "z"

-- | A single auction print. Its condition is one code and its size can be absent.
data Auction = Auction
  { auctionTime :: UTCTime
  , auctionExchange :: Text
  , auctionPrice :: Scientific
  , auctionCondition :: Text
  , auctionSize :: Maybe Int64
  } deriving (Eq, Show)

instance FromJSON Auction where
  parseJSON = withObject "Auction" $ \o ->
    Auction <$> timestamp o <*> o .: "x" <*> o .: "p" <*> o .: "c" <*> o .:! "s"

-- | One trading date with both arrays present, even if one side is empty.
data DailyAuctions = DailyAuctions
  { auctionDate :: Day
  , openingAuctions :: [Auction]
  , closingAuctions :: [Auction]
  } deriving (Eq, Show)

instance FromJSON DailyAuctions where
  parseJSON = withObject "DailyAuctions" $ \o ->
    DailyAuctions <$> parseDay o <*> o .: "o" <*> o .: "c"

-- | History is grouped by symbol even when only one symbol was requested.
-- An absent symbol or an empty page does not imply the end of pagination.
data StockPage a = StockPage
  { pageRows :: Map Text [a]
  , pageToken :: Maybe PageToken
  , pageCurrency :: Maybe Text
  } deriving (Eq, Show)

-- | A flat history array, the returned symbol, cursor and optional currency.
data SingleStockPage a = SingleStockPage
  { singlePageSymbol :: Text
  , singlePageRows :: [a]
  , singlePageToken :: Maybe PageToken
  , singlePageCurrency :: Maybe Text
  } deriving (Eq, Show)

cursor :: Object -> Parser (Maybe PageToken)
cursor obj = do
  token <- obj .: "next_page_token"
  when (maybe False (Text.null . unPageToken) token) $ fail "empty next_page_token"
  pure token

parsePage :: FromJSON a => Key -> Value -> Parser (StockPage a)
parsePage key = withObject "StockPage" $ \o ->
  StockPage <$> o .: key <*> cursor o <*> o .:! "currency"

parseSinglePage :: FromJSON a => Key -> Value -> Parser (SingleStockPage a)
parseSinglePage key = withObject "SingleStockPage" $ \o ->
  SingleStockPage <$> o .: "symbol" <*> o .: key <*> cursor o <*> o .:! "currency"

instance FromJSON (StockPage StockBar) where
  parseJSON = parsePage "bars"
instance FromJSON (StockPage StockQuote) where
  parseJSON = parsePage "quotes"
instance FromJSON (StockPage StockTrade) where
  parseJSON = parsePage "trades"
instance FromJSON (StockPage DailyAuctions) where
  parseJSON = parsePage "auctions"

instance FromJSON (SingleStockPage StockBar) where
  parseJSON = parseSinglePage "bars"
instance FromJSON (SingleStockPage StockQuote) where
  parseJSON = parseSinglePage "quotes"
instance FromJSON (SingleStockPage StockTrade) where
  parseJSON = parseSinglePage "trades"
instance FromJSON (SingleStockPage DailyAuctions) where
  parseJSON = parseSinglePage "auctions"

-- | At most one observation per symbol. Missing symbols need not appear.
data LatestStocks a = LatestStocks
  { latestValues :: Map Text a
  , latestValuesCurrency :: Maybe Text
  } deriving (Eq, Show)

-- | The single-symbol latest endpoints require both symbol and observation.
data LatestStock a = LatestStock
  { latestSymbol :: Text
  , latestValue :: a
  , latestValueCurrency :: Maybe Text
  } deriving (Eq, Show)

parseLatest :: FromJSON a => Key -> Value -> Parser (LatestStocks a)
parseLatest key = withObject "LatestStocks" $ \o ->
  LatestStocks <$> o .: key <*> o .:! "currency"

parseLatestSingle :: FromJSON a => Key -> Value -> Parser (LatestStock a)
parseLatestSingle key = withObject "LatestStock" $ \o ->
  LatestStock <$> o .: "symbol" <*> o .: key <*> o .:! "currency"

instance FromJSON (LatestStocks StockBar) where
  parseJSON = parseLatest "bars"
instance FromJSON (LatestStocks StockQuote) where
  parseJSON = parseLatest "quotes"
instance FromJSON (LatestStocks StockTrade) where
  parseJSON = parseLatest "trades"

instance FromJSON (LatestStock StockBar) where
  parseJSON = parseLatestSingle "bar"
instance FromJSON (LatestStock StockQuote) where
  parseJSON = parseLatestSingle "quote"
instance FromJSON (LatestStock StockTrade) where
  parseJSON = parseLatestSingle "trade"

-- | A flat object. Every component can be absent. The single route also
-- documents optional symbol and currency fields.
data StockSnapshot = StockSnapshot
  { snapshotSymbol :: Maybe Text
  , snapshotCurrency :: Maybe Text
  , snapshotLatestTrade :: Maybe StockTrade
  , snapshotLatestQuote :: Maybe StockQuote
  , snapshotMinuteBar :: Maybe StockBar
  , snapshotDailyBar :: Maybe StockBar
  , snapshotPrevDailyBar :: Maybe StockBar
  } deriving (Eq, Show)

emptySnapshot :: StockSnapshot
emptySnapshot = StockSnapshot Nothing Nothing Nothing Nothing Nothing Nothing Nothing

-- Only these five components belong to stock_snapshot. Symbol and currency
-- extend the single-symbol response, not the entries of a symbol map.
components :: Object -> Parser StockSnapshot
components o = StockSnapshot Nothing Nothing
  <$> o .:! "latestTrade" <*> o .:! "latestQuote" <*> o .:! "minuteBar"
  <*> o .:! "dailyBar" <*> o .:! "prevDailyBar"

instance FromJSON StockSnapshot where
  parseJSON = withObject "StockSnapshot" $ \o -> do
    snapshot <- components o
    symbol <- o .:! "symbol"
    currency <- o .:! "currency"
    pure snapshot { snapshotSymbol = symbol, snapshotCurrency = currency }

-- | The multi-symbol endpoint returns a bare map, without a snapshots key.
newtype StockSnapshots = StockSnapshots { snapshots :: Map Text StockSnapshot }
  deriving (Eq, Show)
instance FromJSON StockSnapshots where
  parseJSON = withObject "StockSnapshots" $ \o -> do
    when (maybe False (/= emptySnapshot) (parseMaybe components o)) $
      fail "expected snapshots keyed by symbol"
    entries <- parseJSON (Object o)
    StockSnapshots <$> traverse components entries

-- | Condition names for the queried tick type and tape.
newtype StockConditions = StockConditions { conditionCodes :: Map Text Text }
  deriving (Eq, Show)
instance FromJSON StockConditions where
  parseJSON value = StockConditions <$> parseJSON value

-- | Venue names for the selected feed.
newtype StockExchanges = StockExchanges { exchangeCodes :: Map Text Text }
  deriving (Eq, Show)
instance FromJSON StockExchanges where
  parseJSON value = StockExchanges <$> parseJSON value
