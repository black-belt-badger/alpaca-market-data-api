{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE OverloadedStrings #-}

-- | US stock v2 REST responses, also exported by "Alpaca.MarketData.Stocks".
-- Stock conditions are arrays, share counts are integral and prices retain
-- decimal precision. "Alpaca.MarketData.Common" supplies the original
-- multi-asset page types.
--
-- An RFC 3339 offset can move a decoded instant outside UTC years
-- 0000–9999. Successful response decoding need not make a timestamp
-- a valid request bound. Check the result of the request builder.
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
-- These REST fields accept negative numbers within their types. Decoding
-- alone does not establish nonnegative OHLC, volume, count or VWAP.
-- Stock and option aggregation rules can select different trades for
-- open and close, high and low, and volume. A print can add volume
-- without changing any price, as with an odd-lot stock trade.
-- Minute and daily stock and option VWAP use trades eligible for both
-- high/low and volume updates. The weight can differ from bar volume.
-- Trade count follows volume eligibility. Other stock and option intervals
-- aggregate constituent bars, summing counts and weighting each constituent
-- VWAP by its bar volume. A stock interval with only an odd-lot print
-- can have executions but no bar. This emission rule is independent of
-- accepting zero-valued fields locally.
-- Stock daily bars use the New York day. Interpret the UTC timestamp
-- with that boundary when grouping stock activity.
data StockBar
  = -- | Aggregate stock observations for one time interval.
    StockBar
      { stockBarTime :: UTCTime -- ^ Start of this bar in UTC. RFC 3339 input with at most nine fractional digits.
      , stockBarOpen :: Scientific -- ^ Provider-reported opening price for the interval.
      , stockBarHigh :: Scientific -- ^ Provider-reported high price for the interval.
      , stockBarLow :: Scientific -- ^ Provider-reported low price for the interval.
      , stockBarClose :: Scientific -- ^ Provider-reported closing price for the interval.
      , stockBarVolume :: Int64 -- ^ Volume in shares.
      , stockBarTradeCount :: Int64 -- ^ Number of reported trades.
      , stockBarVwap :: Scientific -- ^ Volume-weighted average price for the interval.
      }
  deriving (Eq, Show)

instance FromJSON StockBar where
  parseJSON = withObject "StockBar" $ \o ->
    StockBar <$> timestamp o <*> o .: "o" <*> o .: "h" <*> o .: "l"
             <*> o .: "c" <*> o .: "v" <*> o .: "n" <*> o .: "vw"

-- | 'Incorrect' marks the invalidated print, 'Corrected' its replacement.
-- Do not interpret a future update code as an unmodified trade.
data TradeUpdate
  = Canceled -- ^ The original execution was canceled.
  | Incorrect -- ^ Invalidated original print. Exclude it from totals.
  | Corrected -- ^ Replacement for the invalidated print.
  | UnknownUpdate Text -- ^ Preserve a new correction code verbatim.
  deriving (Eq, Show)

-- | Unrecognized text is preserved by 'UnknownUpdate' for forward compatibility.
instance FromJSON TradeUpdate where
  parseJSON = withText "TradeUpdate" $ \value -> pure $ case value of
    "canceled" -> Canceled
    "incorrect" -> Incorrect
    "corrected" -> Corrected
    _ -> UnknownUpdate value

-- | A print with ordered condition flags. The @f@ and @u@ fields may be
-- omitted. Explicit null fails for either.
-- REST permits negative prices. The stream rejects them.
-- An omitted @u@ means the provider considers this print valid.
-- An unfamiliar supplied label is retained as 'UnknownUpdate'.
-- Historical facility coverage starts on 14 December 2026. A missing
-- field on an older print does not establish that no facility was used.
data StockTrade
  = -- | Report a stock execution with venue and trade identifiers.
    StockTrade
      { stockTradeTime :: UTCTime -- ^ UTC timestamp of the observation. RFC 3339 input with at most nine fractional digits.
      , stockTradeId :: Word64 -- ^ Execution identifier assigned by the provider or venue.
      , stockTradeExchange :: Text -- ^ Exchange or venue associated with the observation.
      , stockTradePrice :: Scientific -- ^ Execution price.
      , stockTradeSize :: Word32 -- ^ Quantity executed in shares.
      , stockTradeConditions :: [Text] -- ^ Condition codes supplied with the observation.
      , stockTradeTape :: Text -- ^ Reporting tape code.
      , stockTradeFacility :: Maybe Char -- ^ Reporting facility. A single space is a valid facility.
      , stockTradeUpdate :: Maybe TradeUpdate -- ^ Correction or cancellation indicator when present.
      }
  deriving (Eq, Show)

instance FromJSON StockTrade where
  parseJSON = withObject "StockTrade" $ \o ->
    StockTrade <$> timestamp o <*> o .: "i" <*> o .: "x" <*> o .: "p"
               <*> o .: "s" <*> o .: "c" <*> o .: "z" <*> o .:! "f" <*> o .:! "u"

-- | A zero price can mean no active order. Two condition codes are in
-- bid, ask order. A single code applies to both sides.
-- REST permits negative prices. The stream rejects them.
data StockQuote
  = -- | Represent both sides of the stock quote.
    StockQuote
      { stockQuoteTime :: UTCTime -- ^ UTC timestamp of the observation. RFC 3339 input with at most nine fractional digits.
      , stockQuoteBidExchange :: Text -- ^ Venue quoting the bid.
      , stockQuoteBidPrice :: Scientific -- ^ Quoted buying price.
      , stockQuoteBidSize :: Word32 -- ^ Bid size in shares, or round lots before 3 November 2025.
      , stockQuoteAskExchange :: Text -- ^ Venue quoting the ask.
      , stockQuoteAskPrice :: Scientific -- ^ Quoted selling price.
      , stockQuoteAskSize :: Word32 -- ^ Ask size in shares, or round lots before 3 November 2025.
      , stockQuoteConditions :: [Text] -- ^ Condition codes supplied with the observation.
      , stockQuoteTape :: Text -- ^ Reporting tape code.
      }
  deriving (Eq, Show)

instance FromJSON StockQuote where
  parseJSON = withObject "StockQuote" $ \o ->
    StockQuote <$> timestamp o <*> o .: "bx" <*> o .: "bp" <*> o .: "bs"
               <*> o .: "ax" <*> o .: "ap" <*> o .: "as" <*> o .: "c" <*> o .: "z"

-- | A single auction print. Its condition is one code and its size can be absent.
-- An explicit null size fails. Omit the field for an unavailable size.
data Auction
  = -- | One opening or closing auction print.
    Auction
      { auctionTime :: UTCTime -- ^ UTC timestamp of the observation. RFC 3339, at most nine fractional digits.
      , auctionExchange :: Text -- ^ Exchange or venue associated with the observation.
      , auctionPrice :: Scientific -- ^ Reported price for this instrument.
      , auctionCondition :: Text -- ^ Condition code supplied by the feed.
      , auctionSize :: Maybe Int64 -- ^ Quantity in shares.
      }
  deriving (Eq, Show)

instance FromJSON Auction where
  parseJSON = withObject "Auction" $ \o ->
    Auction <$> timestamp o <*> o .: "x" <*> o .: "p" <*> o .: "c" <*> o .:! "s"

-- | One trading date with both arrays present, even if one side is empty.
data DailyAuctions
  = -- | Group auction prints by trading date.
    DailyAuctions
      { auctionDate :: Day -- ^ Trading date for this set of auctions.
      , openingAuctions :: [Auction] -- ^ Opening auction reports for the date.
      , closingAuctions :: [Auction] -- ^ Closing auction reports for the date.
      }
  deriving (Eq, Show)

instance FromJSON DailyAuctions where
  parseJSON = withObject "DailyAuctions" $ \o ->
    DailyAuctions <$> parseDay o <*> o .: "o" <*> o .: "c"

-- | History is grouped by symbol even when only one symbol was requested.
-- An absent symbol or an empty page does not imply the end of pagination.
-- The @next_page_token@ key is required. Null ends history, an empty
-- string fails, and a nonempty string continues. Omit @currency@ if
-- unavailable. Explicit null for currency fails.
data StockPage a
  = -- | Historical rows grouped by symbol, with optional currency.
    StockPage
      { pageRows :: Map Text [a] -- ^ Array order within each symbol. Map traversal uses key order.
      , pageToken :: Maybe PageToken -- ^ Opaque continuation returned by the service.
      , pageCurrency :: Maybe Text -- ^ Currency code accompanying the amounts.
      }
  deriving (Eq, Show)

-- | A flat history array, the returned symbol, cursor and optional currency.
-- The @next_page_token@ key is required. Null ends history, an empty
-- string fails, and a nonempty string continues. Omit @currency@ if
-- unavailable. Explicit null for currency fails.
data SingleStockPage a
  = -- | Flat historical rows for one returned symbol.
    SingleStockPage
      { singlePageSymbol :: Text -- ^ Provider symbol identifying the instrument.
      , singlePageRows :: [a] -- ^ Returned observations in provider order.
      , singlePageToken :: Maybe PageToken -- ^ Opaque cursor for the next request with the same filters.
      , singlePageCurrency :: Maybe Text -- ^ Currency code accompanying the amounts.
      }
  deriving (Eq, Show)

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
-- The currency key may be absent. Explicit null fails.
data LatestStocks a
  = -- | Map symbols to the latest available observations.
    LatestStocks
      { latestValues :: Map Text a -- ^ Latest results by returned symbol.
      , latestValuesCurrency :: Maybe Text -- ^ Currency code accompanying the amounts.
      }
  deriving (Eq, Show)

-- | The single-symbol latest endpoints require both symbol and observation.
-- The currency key may be absent. Explicit null fails.
data LatestStock a
  = -- | Latest value for a single symbol.
    LatestStock
      { latestSymbol :: Text -- ^ Provider symbol identifying the instrument.
      , latestValue :: a -- ^ Latest result for this symbol.
      , latestValueCurrency :: Maybe Text -- ^ Currency code accompanying the amounts.
      }
  deriving (Eq, Show)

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
-- Known component keys may be absent. An explicit JSON null fails.
-- Only single-symbol decoding reads the optional symbol and currency
-- (omit instead of null). Entries in t'StockSnapshots' leave both unset.
data StockSnapshot
  = -- | Assemble available stock observations for one symbol.
    StockSnapshot
      { snapshotSymbol :: Maybe Text -- ^ Provider symbol identifying the instrument.
      , snapshotCurrency :: Maybe Text -- ^ Currency code accompanying the amounts.
      , snapshotLatestTrade :: Maybe StockTrade -- ^ Most recent available trade.
      , snapshotLatestQuote :: Maybe StockQuote -- ^ Most recent available quote.
      , snapshotMinuteBar :: Maybe StockBar -- ^ Most recent available one-minute bar.
      , snapshotDailyBar :: Maybe StockBar -- ^ Available daily bar.
      , snapshotPrevDailyBar :: Maybe StockBar -- ^ Previous trading day's bar.
      }
  deriving (Eq, Show)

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
-- The flat-response check is heuristic. It rejects a top level that
-- parses as nonempty snapshot components, such as a lone valid
-- @minuteBar@. Otherwise every key is taken as a symbol. Scalar entries
-- fail, but a wrapper or malformed flat response can decode as entries
-- without observations because extra fields inside each object are
-- ignored. Check returned keys and observations against the request.
newtype StockSnapshots
  = -- | Index stock snapshots by symbol.
    StockSnapshots
      { snapshots :: Map Text StockSnapshot -- ^ Snapshot values keyed by symbol.
      }
  deriving (Eq, Show)
instance FromJSON StockSnapshots where
  parseJSON = withObject "StockSnapshots" $ \o -> do
    when (maybe False (/= emptySnapshot) (parseMaybe components o)) $
      fail "expected snapshots keyed by symbol"
    entries <- parseJSON (Object o)
    StockSnapshots <$> traverse components entries

-- | Condition names for the queried tick type and tape.
newtype StockConditions
  = -- | Resolve condition codes to descriptions.
    StockConditions
      { conditionCodes :: Map Text Text -- ^ Descriptions keyed by stock condition code.
      }
  deriving (Eq, Show)
instance FromJSON StockConditions where
  parseJSON value = StockConditions <$> parseJSON value

-- | Venue names for the selected feed.
newtype StockExchanges
  = -- | Resolve stock venue codes to descriptions.
    StockExchanges
      { exchangeCodes :: Map Text Text -- ^ Descriptions keyed by stock exchange code.
      }
  deriving (Eq, Show)
instance FromJSON StockExchanges where
  parseJSON value = StockExchanges <$> parseJSON value
