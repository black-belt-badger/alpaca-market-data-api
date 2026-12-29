{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Event contract discovery and pricing on 'restBaseUrl'. Supply raw,
-- case-sensitive symbols. All builders describe bodyless GETs, with JSON
-- success on HTTP 200. Market data access does not imply trading rights.
module Alpaca.MarketData.EventContracts
  ( Exchange (..)
    -- * Historical prices
  , EventHistory (..), eventHistory, nextEventPage, EventPage (..)
  , eventContractBars, eventContractTrades, eventContractQuotes
    -- * Current prices
  , eventContractLatestBars, eventContractLatestTrades, eventContractLatestQuotes
  , eventContractSnapshots, EventLatest (..), EventSnapshot (..)
  , EventBar (..), EventTrade (..), TakerSide (..), EventQuote (..)
    -- * Discovery
  , CatalogQuery (..), CatalogPage (..), nextCatalogPage
  , ContractFilters (..), defaultContracts, listEventContractContracts
  , EventFilters (..), defaultEvents, listEventContractEvents
  , SeriesFilters (..), defaultSeries, listEventContractSeries
  , listEventContractCategories, Categories (..)
  , Contract (..), ContractType (..), ContractStatus (..), Event (..), Series (..)
  ) where

import Control.Monad (when)
import Data.Aeson (FromJSON (..), Key, Object, Value, withObject, withText, (.:), (.:!))
import qualified Data.Aeson.KeyMap as KM
import Data.Aeson.Types (Parser)
import Data.Char (isControl)
import Data.Int (Int64)
import Data.Map.Strict (Map)
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time (UTCTime)
import Alpaca.Decimal (Decimal, decimalText)
import Alpaca.Endpoint (Endpoint)
import Alpaca.MarketData.Common
import Alpaca.MarketData.Internal
import Alpaca.MarketData.Time (articleTime, timestamp, timeText)
import Alpaca.Models (PageToken (..))

-- | The supported venue. Pricing requires one exchange, discovery allows
-- a list or no restriction.
data Exchange = Kalshi deriving (Eq, Show)

exchangeText :: Exchange -> Text
exchangeText Kalshi = "kalshi"

instance FromJSON Exchange where
  parseJSON = withText "Exchange" $ \x -> case x of
    "kalshi" -> pure Kalshi
    _ -> fail "unknown event contract exchange"

endpoint :: [Text] -> [(Text, Text)] -> Endpoint () a
endpoint suffix = get (["v1","event_contracts"] ++ suffix)

-- | Inclusive timestamps. The end defaults to now. The limit (1–10,000,
-- default 1,000) applies across all symbols. Results are grouped by symbol.
data EventHistory = EventHistory
  { pricingExchange :: Exchange
  , pricingSymbols :: [Text]
  , pricingStart :: UTCTime
  , pricingEnd :: Maybe UTCTime
  , pricingLimit :: Maybe Int
  , pricingSort :: Maybe Sort
  , pricingPageToken :: Maybe PageToken
  } deriving (Eq, Show)

-- | Supply the three required history inputs. Fix the end for repeatable paging.
eventHistory :: Exchange -> [Text] -> UTCTime -> EventHistory
eventHistory venue symbols start = EventHistory venue symbols start Nothing Nothing Nothing Nothing

pricing :: Exchange -> [Text] -> Either Text [(Text, Text)]
pricing venue symbols = do
  value <- symbolsValue (Just 1000) symbols
  pure [("symbols",value), ("exchange",exchangeText venue)]

history :: EventHistory -> Either Text [(Text, Text)]
history q = do
  selection <- pricing (pricingExchange q) (pricingSymbols q)
  start <- timeText (pricingStart q)
  end <- traverse timeText (pricingEnd q)
  when (maybe False (< pricingStart q) (pricingEnd q)) $ Left "start must not be after end"
  page <- pagination 10000 (pricingLimit q) (pricingPageToken q)
  pure $ selection ++ [("start",start)] ++ optional "end" end ++ page
    ++ optional "sort" (sortValue <$> pricingSort q)

-- | Aggregated YES prices. Daily and longer intervals start at New York
-- midnight. Weeks start on Monday.
eventContractBars :: EventHistory -> Timeframe -> Either Text (Endpoint () (EventPage EventBar))
eventContractBars q frame = do
  params <- history q
  interval <- timeframeText frame
  pure $ endpoint ["bars"] (params ++ [("timeframe",interval)])

-- | Historical trades, including the taker's outcome.
eventContractTrades :: EventHistory -> Either Text (Endpoint () (EventPage EventTrade))
eventContractTrades q = endpoint ["trades"] <$> history q

-- | Historical bid and ask prices and sizes for both outcomes.
eventContractQuotes :: EventHistory -> Either Text (Endpoint () (EventPage EventQuote))
eventContractQuotes q = endpoint ["quotes"] <$> history q

-- | Latest bar for each available symbol (up to 1,000 requested).
eventContractLatestBars :: Exchange -> [Text] -> Either Text (Endpoint () (EventLatest EventBar))
eventContractLatestBars x ss = endpoint ["latest","bars"] <$> pricing x ss

-- | Latest trade for each available symbol (up to 1,000 requested).
eventContractLatestTrades :: Exchange -> [Text] -> Either Text (Endpoint () (EventLatest EventTrade))
eventContractLatestTrades x ss = endpoint ["latest","trades"] <$> pricing x ss

-- | Latest quote for each available symbol (up to 1,000 requested).
eventContractLatestQuotes :: Exchange -> [Text] -> Either Text (Endpoint () (EventLatest EventQuote))
eventContractLatestQuotes x ss = endpoint ["latest","quotes"] <$> pricing x ss

-- | Snapshots for up to 1,000 symbols. Missing symbols can be omitted entirely.
eventContractSnapshots :: Exchange -> [Text] -> Either Text (Endpoint () (EventLatest EventSnapshot))
eventContractSnapshots x ss = endpoint ["snapshots"] <$> pricing x ss

-- | A history page may contain only part of one symbol's history.
data EventPage a = EventPage
  { eventRows :: Map Text [a]
  , eventNextToken :: Maybe PageToken
  } deriving (Eq, Show)

parsePage :: FromJSON a => Key -> Value -> Parser (EventPage a)
parsePage key = withObject "EventPage" $ \o -> EventPage <$> o .: key <*> cursor o

instance FromJSON (EventPage EventBar) where parseJSON = parsePage "bars"
instance FromJSON (EventPage EventTrade) where parseJSON = parsePage "trades"
instance FromJSON (EventPage EventQuote) where parseJSON = parsePage "quotes"

-- | Follow a nonempty token even after an empty page. Reuse the same
-- timeframe for bars. The caller budgets requests and detects cycles.
nextEventPage :: EventPage a -> EventHistory -> Maybe EventHistory
nextEventPage page q = do
  token <- eventNextToken page
  if Text.null (unPageToken token) then Nothing else Just q { pricingPageToken = Just token }

-- | A named envelope containing one value per available contract.
newtype EventLatest a = EventLatest { eventValues :: Map Text a } deriving (Eq, Show)

parseLatest :: FromJSON a => Key -> Value -> Parser (EventLatest a)
parseLatest key = withObject "EventLatest" $ \o -> EventLatest <$> o .: key

instance FromJSON (EventLatest EventBar) where parseJSON = parseLatest "bars"
instance FromJSON (EventLatest EventTrade) where parseJSON = parseLatest "trades"
instance FromJSON (EventLatest EventQuote) where parseJSON = parseLatest "quotes"
instance FromJSON (EventLatest EventSnapshot) where parseJSON = parseLatest "snapshots"

-- | YES prices and fractional volume, carried as exact decimal strings.
data EventBar = EventBar
  { eventBarTime :: UTCTime
  , eventOpen :: Decimal
  , eventHigh :: Decimal
  , eventLow :: Decimal
  , eventClose :: Decimal
  , eventVolume :: Decimal
  , eventTradeCount :: Int64
  , eventVwap :: Decimal
  } deriving (Eq, Show)

instance FromJSON EventBar where
  parseJSON = withObject "EventBar" $ \o ->
    EventBar <$> timestamp o <*> price o "o" <*> price o "h" <*> price o "l"
      <*> price o "c" <*> size o "v" <*> o .: "n" <*> price o "vw"

size :: Object -> Key -> Parser Decimal
size o k = do
  d <- o .: k
  when (Text.isPrefixOf "-" (decimalText d)) $ fail "negative market value"
  pure d

price :: Object -> Key -> Parser Decimal
price o k = do
  d <- size o k
  let (whole, fraction) = Text.breakOn "." (decimalText d)
  case Text.dropWhile (== '0') whole of
    "" -> pure d
    "1" | Text.all (== '0') (Text.drop 1 fraction) -> pure d
    _ -> fail "expected an outcome price between 0 and 1"

-- | Outcome that took liquidity.
data TakerSide = Yes | No deriving (Eq, Show)
instance FromJSON TakerSide where
  parseJSON = withText "TakerSide" $ \x -> case x of
    "yes" -> pure Yes
    "no" -> pure No
    _ -> fail "unknown outcome"

-- | The trade price is always the YES price, including for a NO taker.
data EventTrade = EventTrade
  { eventTradeTime :: UTCTime
  , eventTradeExchange :: Exchange
  , eventTradePrice :: Decimal
  , eventTradeSize :: Decimal
  , eventTakerSide :: TakerSide
  } deriving (Eq, Show)
instance FromJSON EventTrade where
  parseJSON = withObject "EventTrade" $ \o ->
    EventTrade <$> timestamp o <*> o .: "x" <*> price o "p" <*> size o "s" <*> o .: "tks"

-- | Retain all four price/size pairs exactly as received, including zeros.
data EventQuote = EventQuote
  { eventQuoteTime :: UTCTime
  , eventQuoteExchange :: Exchange
  , yesBidPrice :: Decimal, yesBidSize :: Decimal
  , yesAskPrice :: Decimal, yesAskSize :: Decimal
  , noBidPrice :: Decimal, noBidSize :: Decimal
  , noAskPrice :: Decimal, noAskSize :: Decimal
  } deriving (Eq, Show)
instance FromJSON EventQuote where
  parseJSON = withObject "EventQuote" $ \o ->
    EventQuote <$> timestamp o <*> o .: "x"
      <*> price o "ybp" <*> size o "ybs" <*> price o "yap" <*> size o "yas"
      <*> price o "nbp" <*> size o "nbs" <*> price o "nap" <*> size o "nas"

-- | Components are independently optional. Present components must be complete.
data EventSnapshot = EventSnapshot
  { latestTrade :: Maybe EventTrade
  , latestQuote :: Maybe EventQuote
  , minuteBar :: Maybe EventBar
  , dailyBar :: Maybe EventBar
  , prevDailyBar :: Maybe EventBar
  } deriving (Eq, Show)
instance FromJSON EventSnapshot where
  parseJSON = withObject "EventSnapshot" $ \o ->
    EventSnapshot <$> o .:! "latestTrade" <*> o .:! "latestQuote" <*> o .:! "minuteBar"
      <*> o .:! "dailyBar" <*> o .:! "prevDailyBar"

-- | Shared catalog filters plus the selectors supported by one operation.
-- Empty lists omit a filter. Limits are 1–5,000 (default 100).
data CatalogQuery filters = CatalogQuery
  { catalogExchanges :: [Exchange]
  , catalogSymbols :: [Text]
  , catalogCategories :: [Text]
  , catalogFilters :: filters
  , catalogLimit :: Maybe Int
  , catalogToken :: Maybe PageToken
  } deriving (Eq, Show)

-- | Lifecycle states for contract selection and decoding.
data ContractStatus = Inactive | Active | Closed | Settled deriving (Eq, Show, Enum, Bounded)

statusText :: ContractStatus -> Text
statusText Inactive = "inactive"
statusText Active = "active"
statusText Closed = "closed"
statusText Settled = "settled"

instance FromJSON ContractStatus where
  parseJSON = withText "ContractStatus" $ \x ->
    maybe (fail "unknown contract status") pure
      (lookup x [(statusText s,s) | s <- [minBound..maxBound]])

-- | Contract-specific filters. Settlement time is an RFC 3339 timestamp.
data ContractFilters = ContractFilters
  { statuses :: [ContractStatus]
  , parentEvents :: [Text]
  , parentSeries :: [Text]
  , settlementAfter :: Maybe UTCTime
  } deriving (Eq, Show)

-- | Event categories apply to the parent series. Contracts are omitted
-- by default. Open events have at least one active contract.
data EventFilters = EventFilters
  { eventSeries :: [Text]
  , hasOpenContracts :: Maybe Bool
  , includeContracts :: Maybe Bool
  } deriving (Eq, Show)

-- | Match at least one exact case-sensitive tag in addition to the other filters.
newtype SeriesFilters = SeriesFilters { seriesFilterTags :: [Text] } deriving (Eq, Show)

-- | List contracts without restrictions.
defaultContracts :: CatalogQuery ContractFilters
defaultContracts = CatalogQuery [] [] [] (ContractFilters [] [] [] Nothing) Nothing Nothing

-- | List events without restrictions or nested contracts.
defaultEvents :: CatalogQuery EventFilters
defaultEvents = CatalogQuery [] [] [] (EventFilters [] Nothing Nothing) Nothing Nothing

-- | List series without restrictions.
defaultSeries :: CatalogQuery SeriesFilters
defaultSeries = CatalogQuery [] [] [] (SeriesFilters []) Nothing Nothing

labels :: Text -> [Text] -> Either Text [(Text,Text)]
labels key xs = do
  when (any (\s -> Text.null (Text.strip s) || Text.any (\c -> c == ',' || isControl c) s) xs) $
    Left ("invalid " <> key <> " list item")
  pure (csv key id xs)

catalog :: Text -> CatalogQuery f -> [(Text,Text)] -> Either Text (Endpoint () (CatalogPage a))
catalog kind q filters = do
  syms <- symbolFilter "symbols" (catalogSymbols q)
  cats <- labels "categories" (catalogCategories q)
  page <- pagination 5000 (catalogLimit q) (catalogToken q)
  pure $ endpoint [kind] $ csv "exchanges" exchangeText (catalogExchanges q)
    ++ syms ++ cats ++ filters ++ page

-- | Discover contracts, including lifecycle and settlement details.
listEventContractContracts :: CatalogQuery ContractFilters -> Either Text (Endpoint () (CatalogPage Contract))
listEventContractContracts q = do
  let f = catalogFilters q
  events <- symbolFilter "event_symbols" (parentEvents f)
  series <- symbolFilter "series_symbols" (parentSeries f)
  after <- traverse timeText (settlementAfter f)
  catalog "contracts" q $ csv "status" statusText (statuses f) ++ events ++ series
    ++ optional "settlement_ts_after" after

-- | Discover events with optional full contract arrays.
listEventContractEvents :: CatalogQuery EventFilters -> Either Text (Endpoint () (CatalogPage Event))
listEventContractEvents q = do
  let f = catalogFilters q
      bool b = if b then "true" else "false"
  series <- symbolFilter "series_symbols" (eventSeries f)
  catalog "events" q $ series ++ optional "has_open_contracts" (bool <$> hasOpenContracts f)
    ++ optional "include_contracts" (bool <$> includeContracts f)

-- | Discover series by category, exchange, symbol and tag.
listEventContractSeries :: CatalogQuery SeriesFilters -> Either Text (Endpoint () (CatalogPage Series))
listEventContractSeries q = do
  tags <- labels "tags" (seriesFilterTags (catalogFilters q))
  catalog "series" q tags

-- | Unpaginated union of categories and tags, optionally by exchange.
listEventContractCategories :: [Exchange] -> Endpoint () Categories
listEventContractCategories = endpoint ["categories"] . csv "exchanges" exchangeText

-- | Bare map from category names to exact tag spellings.
newtype Categories = Categories { categoryTags :: Map Text [Text] } deriving (Eq, Show)
instance FromJSON Categories where
  parseJSON v = Categories <$> parseJSON v

-- | Named list and a required, nullable continuation.
data CatalogPage a = CatalogPage
  { catalogItems :: [a]
  , catalogNextToken :: Maybe PageToken
  } deriving (Eq, Show)

parseCatalog :: FromJSON a => Key -> Value -> Parser (CatalogPage a)
parseCatalog key = withObject "CatalogPage" $ \o -> CatalogPage <$> o .: key <*> cursor o

instance FromJSON (CatalogPage Contract) where parseJSON = parseCatalog "contracts"
instance FromJSON (CatalogPage Event) where parseJSON = parseCatalog "events"
instance FromJSON (CatalogPage Series) where parseJSON = parseCatalog "series"

-- | Preserve all filters on continuation. Check for cycles and enforce a page budget.
nextCatalogPage :: CatalogPage a -> CatalogQuery f -> Maybe (CatalogQuery f)
nextCatalogPage page q = do
  token <- catalogNextToken page
  if Text.null (unPageToken token) then Nothing else Just q { catalogToken = Just token }

-- | A recurring market series, including optional descriptive and volume data.
data Series = Series
  { seriesExchange :: Exchange
  , seriesSymbol :: Text
  , seriesTitle :: Text
  , seriesCategories :: [Text]
  , seriesTags :: [Text]
  , seriesUpdatedAt :: UTCTime
  , seriesSubtitle :: Maybe Text
  , seriesDescription :: Maybe Text
  , seriesType :: Maybe Text
  , recurrenceLabel :: Maybe Text
  , seriesVolume :: Maybe Decimal
  } deriving (Eq, Show)
instance FromJSON Series where
  parseJSON = withObject "Series" $ \o ->
    Series <$> o .: "exchange" <*> o .: "symbol" <*> o .: "title"
      <*> o .: "categories" <*> o .: "tags" <*> articleTime "updated_at" o
      <*> o .:! "subtitle" <*> o .:! "description" <*> o .:! "series_type"
      <*> o .:! "recurrence_label" <*> o .:! "volume"

-- | An event may have no parent series. Omitted children and a requested
-- but empty list of children are distinguishable.
data Event = Event
  { eventExchange :: Exchange
  , eventSymbol :: Text
  , eventTitle :: Text
  , eventUpdatedAt :: UTCTime
  , eventSeriesSymbol :: Maybe Text
  , eventSubtitle :: Maybe Text
  , eventContracts :: Maybe [Contract]
  } deriving (Eq, Show)
instance FromJSON Event where
  parseJSON = withObject "Event" $ \o ->
    Event <$> o .: "exchange" <*> o .: "symbol" <*> o .: "title"
      <*> articleTime "updated_at" o <*> o .:! "series_symbol"
      <*> o .:! "subtitle" <*> o .:! "contracts"

-- | Contract pricing and settlement structure.
data ContractType = Binary | Scalar | Multivariate deriving (Eq, Show)
instance FromJSON ContractType where
  parseJSON = withText "ContractType" $ \x -> case x of
    "binary" -> pure Binary
    "scalar" -> pure Scalar
    "multivariate" -> pure Multivariate
    _ -> fail "unknown contract type"

-- | Full contract row shared by the contracts endpoint and nested events.
-- The exchange's raw status is separate from the normalized lifecycle state.
data Contract = Contract
  { contractExchange :: Exchange
  , contractSymbol :: Text
  , contractEventSymbol :: Text
  , contractType :: ContractType
  , contractStatus :: ContractStatus
  , contractTitle :: Text
  , contractCategories :: [Text]
  , contractTags :: [Text]
  , canCloseEarly :: Bool
  , contractCurrency :: Text
  , contractUpdatedAt :: UTCTime
  , contractSubtitle :: Maybe Text
  , exchangeStatus :: Maybe Text
  , openTime :: Maybe UTCTime
  , closeTime :: Maybe UTCTime
  , expectedResolution :: Maybe UTCTime
  , latestResolution :: Maybe UTCTime
  , settlementTime :: Maybe UTCTime
  , settlementValue :: Maybe Decimal
  , contractResult :: Maybe Text
  , rulesPrimary :: Maybe Text
  , rulesSecondary :: Maybe Text
  } deriving (Eq, Show)

instance FromJSON Contract where
  parseJSON = withObject "Contract" $ \o -> do
    let time key = if KM.member key o then Just <$> articleTime key o else pure Nothing
    when (KM.member "contracts" o) $ fail "contract cannot contain child contracts"
    Contract <$> o .: "exchange" <*> o .: "symbol" <*> o .: "event_symbol"
      <*> o .: "contract_type" <*> o .: "status" <*> o .: "title"
      <*> o .: "categories" <*> o .: "tags" <*> o .: "can_close_early"
      <*> o .: "currency" <*> articleTime "updated_at" o
      <*> o .:! "subtitle" <*> o .:! "exchange_status"
      <*> time "open_ts" <*> time "close_ts" <*> time "expected_resolution_ts"
      <*> time "latest_resolution_ts" <*> time "settlement_ts"
      <*> o .:! "settlement_value" <*> o .:! "result"
      <*> o .:! "rules_primary" <*> o .:! "rules_secondary"
