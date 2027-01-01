{-# LANGUAGE OverloadedStrings #-}

-- | Shared, transport-independent REST contracts.
module Alpaca.MarketData.Common
  ( MarketServer (..), restBaseUrl
  , HistoryQuery (..), Bound (..), defaultHistory, nextHistoryPage
  , MarketQuery (..), Sort (..), Timeframe (..)
  , Bar (..), Trade (..), TradeConditions (..), Quote (..)
  , SymbolPage (..), BarsPage (..), TradesPage (..), QuotesPage (..)
  , marketParameters, validateMarketQuery, timeframeText, nextMarketPage
  ) where

import Control.Applicative ((<|>))
import Control.Monad (when)
import Data.Char (isSpace)
import Data.Aeson (FromJSON (..), Value, withObject, (.:), (.:?))
import Data.Aeson.Key (fromText)
import Data.Aeson.Types (Parser)
import Data.Map.Strict (Map)
import Data.Scientific (Scientific)
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time (Day, UTCTime)
import Data.Time.Format (defaultTimeLocale, formatTime)
import Alpaca.Models (PageToken (..))

-- | HTTPS environments in the Market Data specification. Availability and
-- credentials are determined separately for each service.
data MarketServer
  = MarketProduction -- ^ Select the production data origin.
  | MarketSandbox -- ^ Select the sandbox data origin.
  deriving (Eq, Show)

-- | Origin for REST endpoints, without a trailing slash. The corporate
-- action event stream uses its own HTTPS origin instead.
restBaseUrl :: MarketServer -> Text
restBaseUrl MarketProduction = "https://data.alpaca.markets"
restBaseUrl MarketSandbox = "https://data.sandbox.alpaca.markets"

-- | Time order within each symbol on symbol-first endpoints. A page
-- spanning symbols need not be globally chronological. News uses update time.
data Sort
  = Asc -- ^ Earliest first.
  | Desc -- ^ Latest first.
  deriving (Eq, Show)

-- | Bar intervals. See 'timeframeText' for the supported multiples.
data Timeframe
  = Minutes Int -- ^ Interval in minutes, subject to timeframe validation.
  | Hours Int -- ^ Interval in hours, subject to timeframe validation.
  | Day -- ^ One day using the market-specific aggregation boundary.
  | Week -- ^ Weekly aggregation.
  | Months Int -- ^ Interval in months, subject to timeframe validation.
  deriving (Eq, Show)

-- | Inclusive bound. Dates stay date-only on the wire and compare as
-- midnight UTC when validating a range.
-- These request builders reject years outside 0000–9999 and invalid
-- UTC times of day. A leap second is allowed only at the end of a UTC
-- month. Its placement is checked without consulting a leap-second list.
-- An offset in a response can normalize outside this year range.
-- Check for a rejected bound even when reusing a decoded time.
data Bound
  = DateOnly Day -- ^ Keep a calendar date without adding a time.
  | AtUTC UTCTime -- ^ Use an absolute UTC instant.
  deriving (Eq, Show)

-- | Shared by crypto and option history and news. Use unescaped symbols.
-- Limits apply across symbols. News alone allows an empty symbol list.
-- Crypto and option history reject empty symbol lists, empty symbols,
-- commas, whitespace, controls, reversed bounds, page sizes outside
-- 1–10,000 and empty cursors. Bar builders validate the timeframe.
-- The crypto and option history default is 1,000 rows. The schema
-- defaults to the start of the current day through now. Without real-time
-- access the end is 15 minutes ago and the start at least that old.
-- Use explicit bounds to keep the window fixed while paging.
-- The shared sort default is ascending. News instead defaults to descending
-- update time. On symbol-first routes, time order is within each symbol.
data HistoryQuery
  = -- | Combine symbols, time bounds and per-page filters.
    HistoryQuery
      { historySymbols :: [Text] -- ^ Instruments to include. News permits an empty list for all symbols.
      , historyStart :: Maybe Bound -- ^ Lower bound of the requested time range.
      , historyEnd :: Maybe Bound -- ^ Upper bound of the requested time range.
      , historyLimit :: Maybe Int -- ^ Maximum results requested per page, subject to the route limit.
      , historySort :: Maybe Sort -- ^ Requested result ordering. Omission leaves the default to the service.
      , historyPageToken :: Maybe PageToken -- ^ Cursor from the previous page. Omit for the first page.
      }
  deriving (Eq, Show)

-- | Select symbols and omit all optional history filters.
defaultHistory :: [Text] -> HistoryQuery
defaultHistory symbols = HistoryQuery symbols Nothing Nothing Nothing Nothing Nothing

-- | Resume even an empty page. Keep the location, timeframe and content
-- flags fixed separately. The caller budgets pages and checks for cycles.
-- An absent cursor and an empty token both return 'Nothing'. Strict page
-- decoding rejects empty strings. Check separately restored cursors first.
nextHistoryPage :: Maybe PageToken -> HistoryQuery -> Maybe HistoryQuery
nextHistoryPage (Just token) query | not (Text.null (unPageToken token)) =
  Just query { historyPageToken = Just token }
nextHistoryPage _ _ = Nothing

-- | Pagination tokens are opaque. Keep the other request filters unchanged
-- when resuming so the token remains meaningful to Alpaca.
data MarketQuery
  = -- | Select symbols and UTC bounds for the original bars interface.
    MarketQuery
      { marketSymbols :: [Text] -- ^ Symbols submitted together in this query.
      , marketStart :: Maybe UTCTime -- ^ Lower bound of the requested time range.
      , marketEnd :: Maybe UTCTime -- ^ Upper bound of the requested time range.
      , marketLimit :: Maybe Int -- ^ Page size shared across the requested symbols.
      , marketSort :: Maybe Sort -- ^ Requested result ordering. Omission leaves the default to the service.
      , marketPageToken :: Maybe PageToken -- ^ Cursor from the previous symbol page. Omit initially.
      }
  deriving (Eq, Show)

-- | Validate shared history constraints with an optional symbol-count cap.
-- Reject no symbols, empty names, commas, whitespace, excessive symbol
-- counts, limits outside 1–10,000, empty cursors and reversed bounds.
-- This checks ordering only for timestamps. Non-whitespace control
-- characters can pass here. Use the route builders for wire validation.
validateMarketQuery :: Maybe Int -> MarketQuery -> Either Text ()
validateMarketQuery maxSymbols request = do
  let symbols = marketSymbols request
  when (null symbols) $ Left "at least one symbol is required"
  when (maybe False (length symbols >) maxSymbols) $
    Left "too many symbols"
  when (any (\s -> Text.null s || Text.strip s /= s ||
                       Text.any (\c -> c == ',' || isSpace c) s) symbols) $
    Left "symbol must be nonempty and cannot contain separators or whitespace"
  when (maybe False (\n -> n < 1 || n > 10000) (marketLimit request)) $
    Left "page size must be 1..10000"
  when (maybe False (Text.null . unPageToken) (marketPageToken request)) $
    Left "page token must not be empty"
  case (marketStart request, marketEnd request) of
    (Just start, Just end) | start > end -> Left "start must not be after end"
    _ -> Right ()

-- | Render 1–59 minutes, 1–23 hours, one day or week, or 1, 2, 3, 4,
-- 6 or 12 months using the long spelling of the unit.
timeframeText :: Timeframe -> Either Text Text
timeframeText value = case value of
  Minutes n | n >= 1 && n <= 59 -> Right (Text.pack (show n) <> "Min")
  Hours n | n >= 1 && n <= 23 -> Right (Text.pack (show n) <> "Hour")
  Day -> Right "1Day"
  Week -> Right "1Week"
  Months n | n `elem` [1,2,3,4,6,12] -> Right (Text.pack (show n) <> "Month")
  _ -> Left "invalid aggregation timeframe"

-- | Render a validated legacy query as unescaped pairs.
-- No validation is performed here. Even 'validateMarketQuery' alone
-- does not establish that the symbols and times have valid wire forms.
marketParameters :: MarketQuery -> [(Text, Text)]
marketParameters request =
  [("symbols", Text.intercalate "," (marketSymbols request))]
  ++ maybePair "start" (formatDate <$> marketStart request)
  ++ maybePair "end" (formatDate <$> marketEnd request)
  ++ maybePair "limit" (Text.pack . show <$> marketLimit request)
  ++ maybePair "sort" (sortText <$> marketSort request)
  ++ maybePair "page_token" (unPageToken <$> marketPageToken request)
  where
    formatDate = Text.pack . formatTime defaultTimeLocale "%Y-%m-%dT%H:%M:%S%QZ"
    sortText Asc = "asc"
    sortText Desc = "desc"

-- | Resume with the provider's opaque token, even if this page was empty.
-- The caller decides how many pages to fetch and guards against cycles.
-- The legacy decoder accepts an empty string. Both that malformed cursor
-- and JSON null cause 'Nothing'. Inspect 'symbolPageToken' first if the
-- distinction matters, or use strict stock, option or crypto pages.
-- Keep the same filters. For a wrapped response, import
-- "Alpaca.MarketData.Common", @unPageToken@ from "Alpaca.Models"
-- and @qualified Data.Text as Text@. Reject the empty token explicitly.
--
-- @
-- resumeBars :: BarsPage -> MarketQuery -> Either String (Maybe MarketQuery)
-- resumeBars page query =
--   case symbolPageToken rows of
--     Just token | Text.null (unPageToken token) -> Left \"empty cursor\"
--     _ -> Right (nextMarketPage rows query)
--   where rows = unBarsPage page
-- @
nextMarketPage :: SymbolPage a -> MarketQuery -> Maybe MarketQuery
nextMarketPage page request =
  case symbolPageToken page of
    Just token | not (Text.null (unPageToken token)) ->
      Just request { marketPageToken = Just token }
    _ -> Nothing

maybePair :: Text -> Maybe Text -> [(Text, Text)]
maybePair key value = maybe [] (\v -> [(key,v)]) value

-- | The limit is shared across *all* symbols. A page can therefore contain
-- records for only one symbol even when several were requested.
data SymbolPage a
  = -- | Group returned rows by symbol and keep the continuation separate.
    SymbolPage
      { symbolPageData :: Map Text [a] -- ^ Per-symbol rows. A symbol can be absent on a particular page.
      , symbolPageToken :: Maybe PageToken -- ^ Pass to the next query, or stop when absent.
      }
  deriving (Eq, Show)

parseSymbolPage :: FromJSON a => Text -> Value -> Parser (SymbolPage a)
parseSymbolPage field = withObject "SymbolPage" $ \obj ->
  SymbolPage <$> obj .: fromText field <*> obj .: "next_page_token"

-- | Original grouped @bars@ response for 'nextMarketPage'.
newtype BarsPage
  = -- | Wrap the bars collection for the selected symbols.
    BarsPage
      { unBarsPage :: SymbolPage Bar -- ^ Extract the symbol page before calling 'nextMarketPage'.
      }
  deriving (Eq, Show)
-- | Require both the @bars@ map and @next_page_token@. JSON null marks the last page.
-- Legacy decoding also accepts an empty string, which stops 'nextMarketPage'.
instance FromJSON BarsPage where
  parseJSON value = BarsPage <$> parseSymbolPage "bars" value

-- | Original grouped @trades@ response for 'nextMarketPage'.
newtype TradesPage
  = -- | Wrap executions grouped by symbol.
    TradesPage
      { unTradesPage :: SymbolPage Trade -- ^ Underlying symbol page of trades.
      }
  deriving (Eq, Show)
-- | Require both the @trades@ map and @next_page_token@. JSON null marks the last page.
-- Legacy decoding also accepts an empty string, which stops 'nextMarketPage'.
instance FromJSON TradesPage where
  parseJSON value = TradesPage <$> parseSymbolPage "trades" value

-- | Original grouped @quotes@ response for 'nextMarketPage'.
newtype QuotesPage
  = -- | Wrap quotes grouped by symbol.
    QuotesPage
      { unQuotesPage :: SymbolPage Quote -- ^ Underlying symbol page of quotes.
      }
  deriving (Eq, Show)
-- | Require both the @quotes@ map and @next_page_token@. JSON null marks the last page.
-- Legacy decoding also accepts an empty string, which stops 'nextMarketPage'.
instance FromJSON QuotesPage where
  parseJSON value = QuotesPage <$> parseSymbolPage "quotes" value

-- | Legacy aggregate shared across asset classes. The trade count and
-- volume-weighted average price can be omitted on this interface.
-- Crypto bars can combine quote midpoints and trades. Even with positive
-- volume, highs and lows need not be execution prices.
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
-- Legacy rows use Aeson's timestamp parser directly. Missing and null
-- optional fields both give 'Nothing'. Typed stock, crypto and option
-- rows instead check RFC 3339 fractions to nine digits and can reject null.
data Bar
  = -- | Prices and volume over one interval.
    Bar
      { barTime :: UTCTime -- ^ Start of this bar in UTC.
      , barOpen :: Scientific -- ^ Provider-reported opening price for the interval.
      , barHigh :: Scientific -- ^ Provider-reported high price for the interval.
      , barLow :: Scientific -- ^ Provider-reported low price for the interval.
      , barClose :: Scientific -- ^ Provider-reported closing price for the interval.
      , barVolume :: Scientific -- ^ Traded volume as reported for the instrument.
      , barTradeCount :: Maybe Int -- ^ Number of reported trades.
      , barVwap :: Maybe Scientific -- ^ Volume-weighted average price for the interval.
      }
  deriving (Eq, Show)

instance FromJSON Bar where
  parseJSON = withObject "Bar" $ \o ->
    Bar <$> o .: "t" <*> o .: "o" <*> o .: "h" <*> o .: "l"
        <*> o .: "c" <*> o .: "v" <*> o .:? "n" <*> o .:? "vw"

-- | Stock trade conditions are arrays; option trades may use a single code.
data TradeConditions
  = ConditionList [Text] -- ^ An array of condition codes in wire order.
  | ConditionCode Text -- ^ A single textual condition.
  deriving (Eq, Show)
instance FromJSON TradeConditions where
  parseJSON v = (ConditionList <$> parseJSON v) <|> (ConditionCode <$> parseJSON v)

-- | Legacy print with optional metadata for different asset classes.
-- Use the family-specific builders to enforce required IDs or exchanges.
-- Legacy rows use Aeson's timestamp parser directly. Missing and null
-- optional fields both give 'Nothing'. Typed stock, crypto and option
-- rows instead check RFC 3339 fractions to nine digits and can reject null.
data Trade
  = -- | A single execution with feed-specific metadata.
    Trade
      { tradeTime :: UTCTime -- ^ UTC timestamp of the observation.
      , tradePrice :: Scientific -- ^ Reported price for this instrument.
      , tradeSize :: Scientific -- ^ Quantity reported for this observation.
      , tradeId :: Maybe Integer -- ^ Identifier assigned by the provider.
      , tradeExchange :: Maybe Text -- ^ Exchange or venue associated with the observation.
      , tradeConditions :: Maybe TradeConditions -- ^ Condition codes supplied with the observation.
      , tradeTape :: Maybe Text -- ^ Reporting tape code.
      , tradeTakerSide :: Maybe Text -- ^ Side that took liquidity.
      }
  deriving (Eq, Show)

instance FromJSON Trade where
  parseJSON = withObject "Trade" $ \o ->
    Trade <$> o .: "t" <*> o .: "p" <*> o .: "s"
          <*> o .:? "i" <*> o .:? "x" <*> o .:? "c"
          <*> o .:? "z" <*> o .:? "tks"

-- | Legacy bid and ask with fractional sizes and optional venue details.
-- Legacy rows use Aeson's timestamp parser directly. Missing and null
-- optional fields both give 'Nothing'. Typed stock, crypto and option
-- rows instead check RFC 3339 fractions to nine digits and can reject null.
data Quote
  = -- | One bid and ask observation.
    Quote
      { quoteTime :: UTCTime -- ^ UTC timestamp of the observation.
      , quoteAskPrice :: Scientific -- ^ Quoted selling price.
      , quoteAskSize :: Scientific -- ^ Quantity available at the ask in feed units.
      , quoteBidPrice :: Scientific -- ^ Quoted buying price.
      , quoteBidSize :: Scientific -- ^ Quantity available at the bid in feed units.
      , quoteAskExchange :: Maybe Text -- ^ Venue quoting the ask.
      , quoteBidExchange :: Maybe Text -- ^ Venue quoting the bid.
      , quoteConditions :: Maybe TradeConditions -- ^ Condition codes supplied with the observation.
      , quoteTape :: Maybe Text -- ^ Reporting tape code.
      }
  deriving (Eq, Show)

instance FromJSON Quote where
  parseJSON = withObject "Quote" $ \o ->
    Quote <$> o .: "t" <*> o .: "ap" <*> o .: "as"
          <*> o .: "bp" <*> o .: "bs"
          <*> o .:? "ax" <*> o .:? "bx" <*> o .:? "c"
          <*> o .:? "z"
