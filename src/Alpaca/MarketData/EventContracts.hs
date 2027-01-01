{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Event contract discovery and pricing on 'restBaseUrl'. Supply raw,
-- case-sensitive symbols. All builders describe bodyless GETs, with JSON
-- success on HTTP 200. Market data access does not imply trading rights.
--
-- An RFC 3339 offset can move a decoded instant outside UTC years
-- 0000–9999. Successful response decoding need not make a timestamp
-- a valid request bound. Check the result of the request builder.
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
-- An unfamiliar wire label fails decoding of the containing row.
data Exchange
  = Kalshi -- ^ Select the Kalshi prediction market.
  deriving (Eq, Show)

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
-- Supply 1–1,000 nonempty symbols without commas, whitespace or controls.
-- The builders check the range, page size and nonempty cursor.
-- These request builders reject years outside 0000–9999 and invalid
-- UTC times of day. A leap second is allowed only at the end of a UTC
-- month. Its placement is checked without consulting a leap-second list.
-- Kalshi stream symbols use uppercase letters, digits, dashes and
-- periods. Local checks do not enforce this full provider grammar.
-- For example, lowercase can pass locally and receive stream code 400.
-- The documented sort default is ascending. On symbol-first routes, time
-- order applies within each symbol.
data EventHistory
  = -- | Select pricing history by exchange and contract.
    EventHistory
      { pricingExchange :: Exchange -- ^ Exchange serving the pricing request.
      , pricingSymbols :: [Text] -- ^ Symbols submitted together in this query.
      , pricingStart :: UTCTime -- ^ Lower bound of the requested time range.
      , pricingEnd :: Maybe UTCTime -- ^ Upper bound of the requested time range.
      , pricingLimit :: Maybe Int -- ^ Maximum results requested per page, subject to the route limit.
      , pricingSort :: Maybe Sort -- ^ Requested result ordering. Omission leaves the default to the service.
      , pricingPageToken :: Maybe PageToken -- ^ Cursor from the preceding pricing page.
      }
  deriving (Eq, Show)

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
-- Supply 1–1,000 contract symbols. See t'EventHistory' for validation.
eventContractBars :: EventHistory -> Timeframe -> Either Text (Endpoint () (EventPage EventBar))
eventContractBars q frame = do
  params <- history q
  interval <- timeframeText frame
  pure $ endpoint ["bars"] (params ++ [("timeframe",interval)])

-- | Historical trades, including the taker's outcome.
-- Supply 1–1,000 contract symbols. See t'EventHistory' for validation.
eventContractTrades :: EventHistory -> Either Text (Endpoint () (EventPage EventTrade))
eventContractTrades q = endpoint ["trades"] <$> history q

-- | Historical bid and ask prices and sizes for both outcomes.
-- Supply 1–1,000 contract symbols. See t'EventHistory' for validation.
eventContractQuotes :: EventHistory -> Either Text (Endpoint () (EventPage EventQuote))
eventContractQuotes q = endpoint ["quotes"] <$> history q

-- | Latest bar for each available symbol (up to 1,000 requested).
-- Supply 1–1,000 nonempty symbols. Commas, whitespace or controls return 'Left'.
eventContractLatestBars :: Exchange -> [Text] -> Either Text (Endpoint () (EventLatest EventBar))
eventContractLatestBars x ss = endpoint ["latest","bars"] <$> pricing x ss

-- | Latest trade for each available symbol (up to 1,000 requested).
-- Supply 1–1,000 nonempty symbols. Commas, whitespace or controls return 'Left'.
eventContractLatestTrades :: Exchange -> [Text] -> Either Text (Endpoint () (EventLatest EventTrade))
eventContractLatestTrades x ss = endpoint ["latest","trades"] <$> pricing x ss

-- | Latest quote for each available symbol (up to 1,000 requested).
-- Supply 1–1,000 nonempty symbols. Commas, whitespace or controls return 'Left'.
eventContractLatestQuotes :: Exchange -> [Text] -> Either Text (Endpoint () (EventLatest EventQuote))
eventContractLatestQuotes x ss = endpoint ["latest","quotes"] <$> pricing x ss

-- | Snapshots for up to 1,000 symbols. Missing symbols can be omitted entirely.
-- Supply 1–1,000 nonempty symbols. Commas, whitespace or controls return 'Left'.
eventContractSnapshots :: Exchange -> [Text] -> Either Text (Endpoint () (EventLatest EventSnapshot))
eventContractSnapshots x ss = endpoint ["snapshots"] <$> pricing x ss

-- | A history page may contain only part of one symbol's history.
-- The @next_page_token@ key is required. Null ends pagination. A nonempty
-- string continues. An empty string fails decoding.
data EventPage a
  = -- | Group pricing observations by contract symbol.
    EventPage
      { eventRows :: Map Text [a] -- ^ Array order within each symbol. Map traversal uses key order.
      , eventNextToken :: Maybe PageToken -- ^ Continuation cursor, absent when the result is complete.
      }
  deriving (Eq, Show)

parsePage :: FromJSON a => Key -> Value -> Parser (EventPage a)
parsePage key = withObject "EventPage" $ \o -> EventPage <$> o .: key <*> cursor o

instance FromJSON (EventPage EventBar) where parseJSON = parsePage "bars"
instance FromJSON (EventPage EventTrade) where parseJSON = parsePage "trades"
instance FromJSON (EventPage EventQuote) where parseJSON = parsePage "quotes"

-- | Follow a nonempty token even after an empty page. Reuse the same
-- timeframe for bars. The caller budgets requests and detects cycles.
-- An absent cursor and an empty token both return 'Nothing'. Strict page
-- decoding rejects empty strings. Check separately restored cursors first.
nextEventPage :: EventPage a -> EventHistory -> Maybe EventHistory
nextEventPage page q = do
  token <- eventNextToken page
  if Text.null (unPageToken token) then Nothing else Just q { pricingPageToken = Just token }

-- | A named envelope containing one value per available contract.
newtype EventLatest a
  = -- | Latest observations indexed by contract.
    EventLatest
      { eventValues :: Map Text a -- ^ Contract observations indexed by symbol.
      }
  deriving (Eq, Show)

parseLatest :: FromJSON a => Key -> Value -> Parser (EventLatest a)
parseLatest key = withObject "EventLatest" $ \o -> EventLatest <$> o .: key

instance FromJSON (EventLatest EventBar) where parseJSON = parseLatest "bars"
instance FromJSON (EventLatest EventTrade) where parseJSON = parseLatest "trades"
instance FromJSON (EventLatest EventQuote) where parseJSON = parseLatest "quotes"
instance FromJSON (EventLatest EventSnapshot) where parseJSON = parseLatest "snapshots"

-- | YES prices and fractional contract volume as decimal strings.
-- The REST decoder accepts prices from zero through one inclusive,
-- and nonnegative volume. It rejects a leading minus even on zero.
-- The signed trade count is decoded without a nonnegative check.
data EventBar
  = -- | Aggregate YES prices and volume for one interval.
    EventBar
      { eventBarTime :: UTCTime -- ^ Start of this bar in UTC. RFC 3339, at most nine fractional digits.
      , eventOpen :: Decimal -- ^ First price in the interval.
      , eventHigh :: Decimal -- ^ Highest price in the interval.
      , eventLow :: Decimal -- ^ Lowest price in the interval.
      , eventClose :: Decimal -- ^ Last price in the interval.
      , eventVolume :: Decimal -- ^ Volume in contracts.
      , eventTradeCount :: Int64 -- ^ Number of reported trades.
      , eventVwap :: Decimal -- ^ Volume-weighted average price for the interval.
      }
  deriving (Eq, Show)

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
-- An unfamiliar wire label fails decoding of the containing row.
data TakerSide
  = Yes -- ^ The taker selected YES.
  | No -- ^ The taker selected NO.
  deriving (Eq, Show)
instance FromJSON TakerSide where
  parseJSON = withText "TakerSide" $ \x -> case x of
    "yes" -> pure Yes
    "no" -> pure No
    _ -> fail "unknown outcome"

-- | The trade price is always the YES price, including for a NO taker.
-- REST accepts a decimal-string price from zero through one inclusive
-- and a nonnegative contract size, including zero. Neither may have a minus sign.
data EventTrade
  = -- | A trade priced in YES terms with an independent taker side.
    EventTrade
      { eventTradeTime :: UTCTime -- ^ UTC timestamp of the observation. RFC 3339, at most nine fractional digits.
      , eventTradeExchange :: Exchange -- ^ Exchange or venue associated with the observation.
      , eventTradePrice :: Decimal -- ^ Execution price in YES terms.
      , eventTradeSize :: Decimal -- ^ Quantity executed in contracts.
      , eventTakerSide :: TakerSide -- ^ Outcome of the liquidity taker, independent of price convention.
      }
  deriving (Eq, Show)
instance FromJSON EventTrade where
  parseJSON = withObject "EventTrade" $ \o ->
    EventTrade <$> timestamp o <*> o .: "x" <*> price o "p" <*> size o "s" <*> o .: "tks"

-- | REST validates each decimal-string price (zero through one inclusive)
-- and contract size (nonnegative) separately. Neither may have a minus sign.
-- Zero price does not require zero size here, unlike the stream decoder.
-- For binary contracts the provider describes each populated ask as
-- one minus the opposite bid with the same size. This decoder checks
-- no cross-side equations. Keep missing levels distinct from real quotes.
-- Match exchange and symbol to find the catalog currency.
-- All four price and size pairs are required. Omitting a side fails.
-- A zero price with positive size can pass the REST field checks.
data EventQuote
  = -- | Quote both outcomes separately.
    EventQuote
      { eventQuoteTime :: UTCTime -- ^ UTC timestamp of the observation. RFC 3339, at most nine fractional digits.
      , eventQuoteExchange :: Exchange -- ^ Exchange or venue associated with the observation.
      , yesBidPrice :: Decimal -- ^ Quoted buying price.
      , yesBidSize :: Decimal -- ^ Quantity available at the bid in contracts.
      , yesAskPrice :: Decimal -- ^ Quoted selling price.
      , yesAskSize :: Decimal -- ^ Quantity available at the ask in contracts.
      , noBidPrice :: Decimal -- ^ Quoted buying price.
      , noBidSize :: Decimal -- ^ Quantity available at the bid in contracts.
      , noAskPrice :: Decimal -- ^ Quoted selling price.
      , noAskSize :: Decimal -- ^ Quantity available at the ask in contracts.
      }
  deriving (Eq, Show)
instance FromJSON EventQuote where
  parseJSON = withObject "EventQuote" $ \o ->
    EventQuote <$> timestamp o <*> o .: "x"
      <*> price o "ybp" <*> size o "ybs" <*> price o "yap" <*> size o "yas"
      <*> price o "nbp" <*> size o "nbs" <*> price o "nap" <*> size o "nas"

-- | Components are independently optional. Present components must be complete.
-- Known component keys may be absent. An explicit JSON null fails.
data EventSnapshot
  = -- | Available prices and bars for one contract.
    EventSnapshot
      { latestTrade :: Maybe EventTrade -- ^ Latest contract execution, if available.
      , latestQuote :: Maybe EventQuote -- ^ Latest contract quote, if available.
      , minuteBar :: Maybe EventBar -- ^ Available one-minute aggregate.
      , dailyBar :: Maybe EventBar -- ^ Available daily aggregate.
      , prevDailyBar :: Maybe EventBar -- ^ Previous day's aggregate.
      }
  deriving (Eq, Show)
instance FromJSON EventSnapshot where
  parseJSON = withObject "EventSnapshot" $ \o ->
    EventSnapshot <$> o .:! "latestTrade" <*> o .:! "latestQuote" <*> o .:! "minuteBar"
      <*> o .:! "dailyBar" <*> o .:! "prevDailyBar"

-- | Shared catalog filters plus the selectors supported by one operation.
-- Empty lists omit a filter. Limits are 1–5,000 (default 100).
-- Categories and series tags allow interior spaces. Blank labels, commas
-- and controls fail. Symbols also reject interior whitespace and empty
-- strings. Empty lists omit filters. An empty page cursor fails.
data CatalogQuery filters
  = -- | Page through the catalog with resource-specific filters.
    CatalogQuery
      { catalogExchanges :: [Exchange] -- ^ Restrict the catalog to the selected venues.
      , catalogSymbols :: [Text] -- ^ Symbols submitted together in this query.
      , catalogCategories :: [Text] -- ^ Category filters for this query.
      , catalogFilters :: filters -- ^ Resource-specific selection criteria.
      , catalogLimit :: Maybe Int -- ^ Maximum results requested per page, subject to the route limit.
      , catalogToken :: Maybe PageToken -- ^ Cursor returned by the preceding catalog page.
      }
  deriving (Eq, Show)

-- | Lifecycle states for contract selection and decoding.
-- An unfamiliar wire label fails decoding of the containing row.
data ContractStatus
  = Inactive -- ^ Trading is inactive.
  | Active -- ^ The contract is active.
  | Closed -- ^ Trading has closed.
  | Settled -- ^ Settlement is complete.
  deriving (Eq, Show, Enum, Bounded)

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
data ContractFilters
  = -- | Restrict contract lifecycle and parent relationships.
    ContractFilters
      { statuses :: [ContractStatus] -- ^ Lifecycle states to include.
      , parentEvents :: [Text] -- ^ Restrict contracts to these event symbols.
      , parentSeries :: [Text] -- ^ Restrict contracts to these series symbols.
      , settlementAfter :: Maybe UTCTime -- ^ UTC settlement cutoff used by the contract filter.
      }
  deriving (Eq, Show)

-- | Event categories apply to the parent series. Contracts are omitted
-- by default. Open events have at least one active contract.
data EventFilters
  = -- | Restrict parent series and control nested contracts.
    EventFilters
      { eventSeries :: [Text] -- ^ Restrict events to these series.
      , hasOpenContracts :: Maybe Bool -- ^ 'True' selects events with at least one 'Active' child. False does not promise closed-only results.
      , includeContracts :: Maybe Bool -- ^ Request embedded contracts in each event.
      }
  deriving (Eq, Show)

-- | Match at least one exact case-sensitive tag in addition to the other filters.
newtype SeriesFilters
  = -- | Filter series using exact tags.
    SeriesFilters
      { seriesFilterTags :: [Text] -- ^ Exact tags to filter the series.
      }
  deriving (Eq, Show)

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
newtype Categories
  = -- | Map categories to their tags.
    Categories
      { categoryTags :: Map Text [Text] -- ^ Available tags grouped by category.
      }
  deriving (Eq, Show)
instance FromJSON Categories where
  parseJSON v = Categories <$> parseJSON v

-- | Named list and a required, nullable continuation.
-- The @next_page_token@ key is required. Null ends pagination. A nonempty
-- string continues. An empty string fails decoding.
data CatalogPage a
  = -- | Catalog entries in response order.
    CatalogPage
      { catalogItems :: [a] -- ^ Entries in the order returned.
      , catalogNextToken :: Maybe PageToken -- ^ Continuation cursor, absent when the result is complete.
      }
  deriving (Eq, Show)

parseCatalog :: FromJSON a => Key -> Value -> Parser (CatalogPage a)
parseCatalog key = withObject "CatalogPage" $ \o -> CatalogPage <$> o .: key <*> cursor o

instance FromJSON (CatalogPage Contract) where parseJSON = parseCatalog "contracts"
instance FromJSON (CatalogPage Event) where parseJSON = parseCatalog "events"
instance FromJSON (CatalogPage Series) where parseJSON = parseCatalog "series"

-- | Preserve all filters on continuation. Check for cycles and enforce a page budget.
-- An absent cursor and an empty token both return 'Nothing'. Strict page
-- decoding rejects empty strings. Check separately restored cursors first.
nextCatalogPage :: CatalogPage a -> CatalogQuery f -> Maybe (CatalogQuery f)
nextCatalogPage page q = do
  token <- catalogNextToken page
  if Text.null (unPageToken token) then Nothing else Just q { catalogToken = Just token }

-- | A recurring market series, including optional descriptive and volume data.
-- Omit unavailable optional fields. Explicit null for any of these
-- fields rejects the row.
data Series
  = -- | A family of related events.
    Series
      { seriesExchange :: Exchange -- ^ Exchange or venue associated with the observation.
      , seriesSymbol :: Text -- ^ Provider symbol identifying the instrument.
      , seriesTitle :: Text -- ^ Display title supplied by the provider.
      , seriesCategories :: [Text] -- ^ Categories associated with this entry.
      , seriesTags :: [Text] -- ^ Provider classification tags.
      , seriesUpdatedAt :: UTCTime -- ^ Last revision time in UTC. RFC 3339, fraction truncated after twelve digits.
      , seriesSubtitle :: Maybe Text -- ^ Additional title text when supplied.
      , seriesDescription :: Maybe Text -- ^ Description of this family of events.
      , seriesType :: Maybe Text -- ^ Provider series classification.
      , recurrenceLabel :: Maybe Text -- ^ Frequency or recurrence description.
      , seriesVolume :: Maybe Decimal -- ^ Lifetime volume for the series, when supplied.
      }
  deriving (Eq, Show)
instance FromJSON Series where
  parseJSON = withObject "Series" $ \o ->
    Series <$> o .: "exchange" <*> o .: "symbol" <*> o .: "title"
      <*> o .: "categories" <*> o .: "tags" <*> articleTime "updated_at" o
      <*> o .:! "subtitle" <*> o .:! "description" <*> o .:! "series_type"
      <*> o .:! "recurrence_label" <*> o .:! "volume"

-- | An event may have no parent series. Omitted children and a requested
-- but empty list of children are distinguishable.
-- Omit unavailable optional fields. Explicit null for any of these
-- fields rejects the row.
data Event
  = -- | A question or occurrence with related contracts.
    Event
      { eventExchange :: Exchange -- ^ Exchange or venue associated with the observation.
      , eventSymbol :: Text -- ^ Provider symbol identifying the instrument.
      , eventTitle :: Text -- ^ Display title supplied by the provider.
      , eventUpdatedAt :: UTCTime -- ^ Last revision time in UTC. RFC 3339, fraction truncated after twelve digits.
      , eventSeriesSymbol :: Maybe Text -- ^ Parent series identifier, if supplied.
      , eventSubtitle :: Maybe Text -- ^ Additional title text when supplied.
      , eventContracts :: Maybe [Contract] -- ^ Embedded contracts when included in the response.
      }
  deriving (Eq, Show)
instance FromJSON Event where
  parseJSON = withObject "Event" $ \o ->
    Event <$> o .: "exchange" <*> o .: "symbol" <*> o .: "title"
      <*> articleTime "updated_at" o <*> o .:! "series_symbol"
      <*> o .:! "subtitle" <*> o .:! "contracts"

-- | Provider contract type label. Consult the contract terms for settlement.
-- An unfamiliar wire label fails decoding of the containing row.
data ContractType
  = Binary -- ^ Wire label @binary@.
  | Scalar -- ^ Wire label @scalar@.
  | Multivariate -- ^ Wire label @multivariate@.
  deriving (Eq, Show)
instance FromJSON ContractType where
  parseJSON = withText "ContractType" $ \x -> case x of
    "binary" -> pure Binary
    "scalar" -> pure Scalar
    "multivariate" -> pure Multivariate
    _ -> fail "unknown contract type"

-- | Full contract row shared by the contracts endpoint and nested events.
-- The exchange's raw status is separate from the normalized lifecycle state.
-- Omit unavailable optional fields. Explicit null for any of these
-- fields rejects the row. The @contracts@ key must be absent.
data Contract
  = -- | A tradable outcome belonging to one event.
    Contract
      { contractExchange :: Exchange -- ^ Exchange or venue associated with the observation.
      , contractSymbol :: Text -- ^ Provider symbol identifying the instrument.
      , contractEventSymbol :: Text -- ^ Parent event identifier.
      , contractType :: ContractType -- ^ Outcome structure for this contract.
      , contractStatus :: ContractStatus -- ^ Current contract lifecycle state.
      , contractTitle :: Text -- ^ Display title supplied by the provider.
      , contractCategories :: [Text] -- ^ Categories associated with this entry.
      , contractTags :: [Text] -- ^ Provider classification tags.
      , canCloseEarly :: Bool -- ^ 'True' means the contract may settle before the scheduled window. 'settlementTime' is decoded independently.
      , contractCurrency :: Text -- ^ Denomination for this contract, including its stream prices.
      , contractUpdatedAt :: UTCTime -- ^ Last revision time in UTC. RFC 3339, fraction truncated after twelve digits.
      , contractSubtitle :: Maybe Text -- ^ Additional title text when supplied.
      , exchangeStatus :: Maybe Text -- ^ Original status on the exchange when available.
      , openTime :: Maybe UTCTime -- ^ Past or future trading open in UTC. RFC 3339, fraction truncated after twelve digits.
      , closeTime :: Maybe UTCTime -- ^ Past or future trading close in UTC. RFC 3339, fraction truncated after twelve digits.
      , expectedResolution :: Maybe UTCTime -- ^ Expected resolution instant in UTC. RFC 3339, fraction truncated after twelve digits.
      , latestResolution :: Maybe UTCTime -- ^ Latest allowed resolution time if delayed, in UTC. RFC 3339, fraction truncated after twelve digits.
      , settlementTime :: Maybe UTCTime -- ^ Actual settlement instant in UTC. RFC 3339, fraction truncated after twelve digits.
      , settlementValue :: Maybe Decimal -- ^ Reported settlement amount, preserving decimal precision.
      , contractResult :: Maybe Text -- ^ Resolution result from the provider.
      , rulesPrimary :: Maybe Text -- ^ Primary resolution rules.
      , rulesSecondary :: Maybe Text -- ^ Supplemental resolution rules.
      }
  deriving (Eq, Show)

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
