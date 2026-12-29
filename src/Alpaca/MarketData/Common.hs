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
data MarketServer = MarketProduction | MarketSandbox deriving (Eq, Show)

-- | Origin for REST endpoints, without a trailing slash. The corporate
-- action event stream uses its own HTTPS origin instead.
restBaseUrl :: MarketServer -> Text
restBaseUrl MarketProduction = "https://data.alpaca.markets"
restBaseUrl MarketSandbox = "https://data.sandbox.alpaca.markets"

-- | Chronological order. News sorts on update time.
data Sort = Asc | Desc deriving (Eq, Show)

-- | Bar intervals. See 'timeframeText' for the supported multiples.
data Timeframe = Minutes Int | Hours Int | Day | Week | Months Int
  deriving (Eq, Show)

-- | Inclusive bound. Dates stay date-only on the wire and compare as
-- midnight UTC when validating a range.
data Bound = DateOnly Day | AtUTC UTCTime deriving (Eq, Show)

-- | Shared by crypto and option history and news. Use unescaped symbols.
-- Limits apply across symbols. News alone allows an empty symbol list.
data HistoryQuery = HistoryQuery
  { historySymbols :: [Text]
  , historyStart :: Maybe Bound
  , historyEnd :: Maybe Bound
  , historyLimit :: Maybe Int
  , historySort :: Maybe Sort
  , historyPageToken :: Maybe PageToken
  } deriving (Eq, Show)

-- | Select symbols and omit all optional history filters.
defaultHistory :: [Text] -> HistoryQuery
defaultHistory symbols = HistoryQuery symbols Nothing Nothing Nothing Nothing Nothing

-- | Resume even an empty page. Keep the location, timeframe and content
-- flags fixed separately. The caller budgets pages and checks for cycles.
nextHistoryPage :: Maybe PageToken -> HistoryQuery -> Maybe HistoryQuery
nextHistoryPage (Just token) query | not (Text.null (unPageToken token)) =
  Just query { historyPageToken = Just token }
nextHistoryPage _ _ = Nothing

-- | Pagination tokens are opaque. Keep the other request filters unchanged
-- when resuming so the token remains meaningful to Alpaca.
data MarketQuery = MarketQuery
  { marketSymbols :: [Text]
  , marketStart :: Maybe UTCTime
  , marketEnd :: Maybe UTCTime
  , marketLimit :: Maybe Int
  , marketSort :: Maybe Sort
  , marketPageToken :: Maybe PageToken
  } deriving (Eq, Show)

-- | Validate shared history constraints with an optional symbol-count cap.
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
data SymbolPage a = SymbolPage
  { symbolPageData :: Map Text [a]
  , symbolPageToken :: Maybe PageToken
  } deriving (Eq, Show)

parseSymbolPage :: FromJSON a => Text -> Value -> Parser (SymbolPage a)
parseSymbolPage field = withObject "SymbolPage" $ \obj ->
  SymbolPage <$> obj .: fromText field <*> obj .: "next_page_token"

-- | Original grouped @bars@ response for 'nextMarketPage'.
newtype BarsPage = BarsPage { unBarsPage :: SymbolPage Bar }
  deriving (Eq, Show)
instance FromJSON BarsPage where
  parseJSON value = BarsPage <$> parseSymbolPage "bars" value

-- | Original grouped @trades@ response for 'nextMarketPage'.
newtype TradesPage = TradesPage { unTradesPage :: SymbolPage Trade }
  deriving (Eq, Show)
instance FromJSON TradesPage where
  parseJSON value = TradesPage <$> parseSymbolPage "trades" value

-- | Original grouped @quotes@ response for 'nextMarketPage'.
newtype QuotesPage = QuotesPage { unQuotesPage :: SymbolPage Quote }
  deriving (Eq, Show)
instance FromJSON QuotesPage where
  parseJSON value = QuotesPage <$> parseSymbolPage "quotes" value

-- | Legacy aggregate shared across asset classes. The trade count and
-- volume-weighted average price can be omitted on this interface.
data Bar = Bar
  { barTime :: UTCTime
  , barOpen :: Scientific
  , barHigh :: Scientific
  , barLow :: Scientific
  , barClose :: Scientific
  , barVolume :: Scientific
  , barTradeCount :: Maybe Int
  , barVwap :: Maybe Scientific
  } deriving (Eq, Show)

instance FromJSON Bar where
  parseJSON = withObject "Bar" $ \o ->
    Bar <$> o .: "t" <*> o .: "o" <*> o .: "h" <*> o .: "l"
        <*> o .: "c" <*> o .: "v" <*> o .:? "n" <*> o .:? "vw"

-- | Stock trade conditions are arrays; option trades may use a single code.
data TradeConditions = ConditionList [Text] | ConditionCode Text
  deriving (Eq, Show)
instance FromJSON TradeConditions where
  parseJSON v = (ConditionList <$> parseJSON v) <|> (ConditionCode <$> parseJSON v)

-- | Legacy print with optional metadata for different asset classes.
-- Use the family-specific builders to enforce required IDs or exchanges.
data Trade = Trade
  { tradeTime :: UTCTime
  , tradePrice :: Scientific
  , tradeSize :: Scientific
  , tradeId :: Maybe Integer
  , tradeExchange :: Maybe Text
  , tradeConditions :: Maybe TradeConditions
  , tradeTape :: Maybe Text
  , tradeTakerSide :: Maybe Text
  } deriving (Eq, Show)

instance FromJSON Trade where
  parseJSON = withObject "Trade" $ \o ->
    Trade <$> o .: "t" <*> o .: "p" <*> o .: "s"
          <*> o .:? "i" <*> o .:? "x" <*> o .:? "c"
          <*> o .:? "z" <*> o .:? "tks"

-- | Legacy bid and ask with fractional sizes and optional venue details.
data Quote = Quote
  { quoteTime :: UTCTime
  , quoteAskPrice :: Scientific
  , quoteAskSize :: Scientific
  , quoteBidPrice :: Scientific
  , quoteBidSize :: Scientific
  , quoteAskExchange :: Maybe Text
  , quoteBidExchange :: Maybe Text
  , quoteConditions :: Maybe TradeConditions
  , quoteTape :: Maybe Text
  } deriving (Eq, Show)

instance FromJSON Quote where
  parseJSON = withObject "Quote" $ \o ->
    Quote <$> o .: "t" <*> o .: "ap" <*> o .: "as"
          <*> o .: "bp" <*> o .: "bs"
          <*> o .:? "ax" <*> o .:? "bx" <*> o .:? "c"
          <*> o .:? "z"
