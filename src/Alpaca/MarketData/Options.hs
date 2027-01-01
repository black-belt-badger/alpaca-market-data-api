{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Options v1beta1. Supply up to 100 contract symbols, or a single
-- underlying for 'optionChain'. For Basic, end history at least 15 minutes
-- ago and select 'Indicative' explicitly for latest values and snapshots.
--
-- An RFC 3339 offset can move a decoded instant outside UTC years
-- 0000–9999. Successful response decoding need not make a timestamp
-- a valid request bound. Check the result of the request builder.
module Alpaca.MarketData.Options
  ( -- * History
    optionBarsWith, optionTradesWith, OptionPage (..)
    -- * Latest trades and quotes
  , OptionFeed (..), optionLatestQuotes, optionLatestTrades, OptionLatest (..)
    -- * Snapshots and chains
  , SnapshotQuery (..), defaultSnapshotQuery, nextSnapshotPage
  , ChainFilters (..), defaultChainFilters, OptionType (..)
  , optionSnapshots, optionChain, OptionSnapshots (..)
    -- * Rows
  , OptionBar (..), OptionTrade (..), OptionQuote (..), OptionSnapshot (..), Greeks (..)
    -- * Code lookups
  , OptionTick (..), optionMetaConditions, optionMetaExchanges
  , OptionConditions (..), OptionExchanges (..)
    -- * Original multi-asset page interface
  , optionBars, optionTrades
  ) where

import Control.Monad (when)
import Data.Aeson (FromJSON (..), Key, Value, withObject, (.:), (.:!))
import Data.Aeson.Types (Parser)
import Data.Int (Int64)
import Data.Map.Strict (Map)
import Data.Scientific (Scientific)
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time (Day, UTCTime)
import Data.Word (Word32)
import Alpaca.Endpoint (Endpoint)
import Alpaca.MarketData.Common
import Alpaca.MarketData.Internal
import Alpaca.MarketData.Time (dayText, timestamp)
import Alpaca.Models (PageToken (..))

options :: [Text] -> [(Text, Text)] -> Endpoint () a
options suffix = get (["v1beta1","options"] ++ suffix)

history :: Text -> HistoryQuery -> Maybe Timeframe -> Either Text (Endpoint () a)
history kind q frame = options [kind] <$> historyParameters (Just 100) q frame

-- | Aggregates for 1–100 contracts. Limit 1–10,000 rows across contracts.
optionBarsWith :: HistoryQuery -> Timeframe -> Either Text (Endpoint () (OptionPage OptionBar))
optionBarsWith q frame = history "bars" q (Just frame)

-- | Historical trades grouped by contract for 1–100 symbols. History has no feed parameter.
optionTradesWith :: HistoryQuery -> Either Text (Endpoint () (OptionPage OptionTrade))
optionTradesWith q = history "trades" q Nothing

-- | Original bars interface for 1–100 contracts. Use 'optionBarsWith' for date bounds and response currency.
optionBars :: MarketQuery -> Timeframe -> Either Text (Endpoint () BarsPage)
optionBars q frame = history "bars" (fromMarketQuery q) (Just frame)

-- | Original trades interface for 1–100 contracts. Use 'optionTradesWith' for strict option rows.
optionTrades :: MarketQuery -> Either Text (Endpoint () TradesPage)
optionTrades q = history "trades" (fromMarketQuery q) Nothing

-- | The free 'Indicative' feed has modified quotes and delayed trades.
-- 'Opra' requires entitlement. Omitting the feed leaves selection to Alpaca.
-- For latest and snapshot requests the documented default is OPRA for
-- a subscribed broker partner using partner credentials or an account with
-- a real-time subscription and signed OPRA agreement. Otherwise it is
-- indicative. Specify the feed to avoid relying on account defaults.
data OptionFeed
  = Indicative -- ^ Indicative options data available on Basic.
  | Opra -- ^ Official options feed requiring entitlement.
  deriving (Eq, Show)

feedText :: OptionFeed -> Text
feedText Indicative = "indicative"
feedText Opra = "opra"

latest :: Text -> [Text] -> Maybe OptionFeed -> Either Text (Endpoint () (OptionLatest a))
latest kind contracts feed = do
  symbols <- symbolsValue (Just 100) contracts
  pure $ options [kind,"latest"] (("symbols",symbols) : optional "feed" (feedText <$> feed))

-- | Most recent quote per available contract. Supply 1–100 contract symbols.
-- Invalid counts or symbols return 'Left'. See 'OptionFeed' for access.
optionLatestQuotes :: [Text] -> Maybe OptionFeed -> Either Text (Endpoint () (OptionLatest OptionQuote))
optionLatestQuotes = latest "quotes"

-- | Most recent trade per available contract. Supply 1–100 contract symbols.
-- Invalid counts or symbols return 'Left'. See 'OptionFeed' for access.
optionLatestTrades :: [Text] -> Maybe OptionFeed -> Either Text (Endpoint () (OptionLatest OptionTrade))
optionLatestTrades = latest "trades"

-- | Filters common to snapshots and chains. The inclusive update bound
-- applies to either tick. The limit is 1–1,000 per page, default 100.
data SnapshotQuery
  = -- | Page and feed filters shared by chain and snapshot requests.
    SnapshotQuery
      { snapshotFeed :: Maybe OptionFeed -- ^ Options feed for this query. An explicit feed still requires access.
      , snapshotUpdatedSince :: Maybe Bound -- ^ Include a snapshot if either trade or quote meets the cutoff. The other tick may be older.
      , snapshotLimit :: Maybe Int -- ^ Maximum results requested per page, subject to the route limit.
      , snapshotPageToken :: Maybe PageToken -- ^ Cursor from the preceding snapshot response.
      }
  deriving (Eq, Show)

-- | Omit optional parameters. Set 'snapshotFeed' explicitly for Basic.
defaultSnapshotQuery :: SnapshotQuery
defaultSnapshotQuery = SnapshotQuery Nothing Nothing Nothing Nothing

-- | Continue either snapshot operation even if the contract map is empty.
-- Keep the same contracts or underlying and chain filters. Check for cycles.
-- An absent cursor and an empty token both return 'Nothing'. Strict page
-- decoding rejects empty strings. Check separately restored cursors first.
nextSnapshotPage :: OptionSnapshots -> SnapshotQuery -> Maybe SnapshotQuery
nextSnapshotPage page q = case optionNextToken page of
  Just token | not (Text.null (unPageToken token)) -> Just q { snapshotPageToken = Just token }
  _ -> Nothing

snapshotParameters :: SnapshotQuery -> Either Text [(Text, Text)]
snapshotParameters q = do
  when (maybe False (\n -> n < 1 || n > 1000) (snapshotLimit q)) $
    Left "snapshot limit must be 1..1000"
  since <- traverse boundText (snapshotUpdatedSince q)
  token <- traverse tokenValue (snapshotPageToken q)
  pure $ optional "feed" (feedText <$> snapshotFeed q)
    ++ optional "updated_since" since ++ optional "limit" (shown <$> snapshotLimit q)
    ++ optional "page_token" token

-- | Latest observations for 1–100 contract symbols. Invalid counts, symbols
-- or snapshot parameters return 'Left'. Continue with 'nextSnapshotPage'.
optionSnapshots :: [Text] -> SnapshotQuery -> Either Text (Endpoint () OptionSnapshots)
optionSnapshots contracts q = do
  symbols <- symbolsValue (Just 100) contracts
  params <- snapshotParameters q
  pure $ options ["snapshots"] (("symbols",symbols) : params)

-- | Restrict a chain to calls or puts.
data OptionType
  = Call -- ^ Select call options.
  | Put -- ^ Select put options.
  deriving (Eq, Show)

-- | Chain-only filters. Strike and expiration ranges include both ends.
-- An exact expiration must satisfy any supplied range.
data ChainFilters
  = -- | Narrow the contract set for one underlying.
    ChainFilters
      { chainType :: Maybe OptionType -- ^ Restrict the chain to calls or puts.
      , strikePriceGte :: Maybe Scientific -- ^ Inclusive minimum strike price.
      , strikePriceLte :: Maybe Scientific -- ^ Inclusive maximum strike price.
      , expirationDate :: Maybe Day -- ^ Exact contract expiry date.
      , expirationDateGte :: Maybe Day -- ^ Earliest included expiry date.
      , expirationDateLte :: Maybe Day -- ^ Latest included expiry date.
      , rootSymbol :: Maybe Text -- ^ Option root to match.
      }
  deriving (Eq, Show)

-- | No restrictions beyond the underlying and t'SnapshotQuery'.
defaultChainFilters :: ChainFilters
defaultChainFilters = ChainFilters Nothing Nothing Nothing Nothing Nothing Nothing Nothing

-- | A single underlying is one unescaped path segment. Root symbol is an
-- independent query filter. Each response map key identifies a contract.
-- Return 'Left' for empty underlying or root symbols, whitespace, commas
-- or controls in either, or @.@ or @..@ as the underlying. Strike and
-- expiration ranges must be ordered. An exact expiration must satisfy both
-- bounds. Dates require four-digit years. t'SnapshotQuery' limits and
-- cursor checks also apply.
optionChain :: Text -> SnapshotQuery -> ChainFilters -> Either Text (Endpoint () OptionSnapshots)
optionChain underlying q filters = do
  _ <- symbolsValue Nothing [underlying]
  when (underlying == "." || underlying == "..") $ Left "invalid underlying path segment"
  params <- snapshotParameters q
  root <- traverse (symbolsValue Nothing . pure) (rootSymbol filters)
  exact <- traverse dayText (expirationDate filters)
  lower <- traverse dayText (expirationDateGte filters)
  upper <- traverse dayText (expirationDateLte filters)
  when (inverted (strikePriceGte filters) (strikePriceLte filters)) $
    Left "inverted strike range"
  when (inverted lower upper || inverted lower exact || inverted exact upper) $
    Left "inconsistent expiration filters"
  pure $ options ["snapshots",underlying] $ params
    ++ optional "type" (typeText <$> chainType filters)
    ++ optional "strike_price_gte" (shown <$> strikePriceGte filters)
    ++ optional "strike_price_lte" (shown <$> strikePriceLte filters)
    ++ optional "expiration_date" exact ++ optional "expiration_date_gte" lower
    ++ optional "expiration_date_lte" upper ++ optional "root_symbol" root
  where
    inverted (Just a) (Just b) = a > b
    inverted _ _ = False
    typeText Call = "call"
    typeText Put = "put"

-- | Conditions are specific to the tick type. Option lookups take no tape.
data OptionTick
  = OptionTradeTick -- ^ Request trade condition metadata.
  | OptionQuoteTick -- ^ Request quote condition metadata.
  deriving (Eq, Show)

-- | Condition code descriptions for trades or quotes.
optionMetaConditions :: OptionTick -> Endpoint () OptionConditions
optionMetaConditions tick = options ["meta","conditions",kind] []
  where
    kind = case tick of
      OptionTradeTick -> "trade"
      OptionQuoteTick -> "quote"

-- | Option venue codes. This route has no feed selector.
optionMetaExchanges :: Endpoint () OptionExchanges
optionMetaExchanges = options ["meta","exchanges"] []

-- | Bare map from a case-sensitive condition code to its description.
newtype OptionConditions
  = -- | Map option condition codes to descriptions.
    OptionConditions
      { optionConditions :: Map Text Text -- ^ Descriptions keyed by option condition code.
      }
  deriving (Eq, Show)
instance FromJSON OptionConditions where
  parseJSON value = OptionConditions <$> parseJSON value

-- | Bare map from a case-sensitive exchange code to the venue name.
newtype OptionExchanges
  = -- | Map option venue codes to descriptions.
    OptionExchanges
      { optionExchanges :: Map Text Text -- ^ Descriptions keyed by option venue code.
      }
  deriving (Eq, Show)
instance FromJSON OptionExchanges where
  parseJSON value = OptionExchanges <$> parseJSON value

-- | History by contract, with optional currency. Supply 'optionPageToken'
-- to 'nextHistoryPage' even when the map is empty.
-- The @next_page_token@ key is required. Null ends history, an empty
-- string fails, and a nonempty string continues. Omit @currency@ if
-- unavailable. Explicit null for currency fails.
data OptionPage a
  = -- | Historical rows indexed by contract.
    OptionPage
      { optionRows :: Map Text [a] -- ^ Array order within each symbol. Map traversal uses key order.
      , optionPageToken :: Maybe PageToken -- ^ Opaque cursor for the next request with the same filters.
      , optionCurrency :: Maybe Text -- ^ Currency code accompanying the amounts.
      }
  deriving (Eq, Show)

parsePage :: FromJSON a => Key -> Value -> Parser (OptionPage a)
parsePage key = withObject "OptionPage" $ \o ->
  OptionPage <$> o .: key <*> cursor o <*> o .:! "currency"

instance FromJSON (OptionPage OptionBar) where
  parseJSON = parsePage "bars"
instance FromJSON (OptionPage OptionTrade) where
  parseJSON = parsePage "trades"

-- | One tick per returned contract. Unavailable contracts may be omitted.
newtype OptionLatest a
  = -- | Most recent observation per returned contract.
    OptionLatest
      { optionValues :: Map Text a -- ^ Latest observations by contract symbol.
      }
  deriving (Eq, Show)
instance FromJSON (OptionLatest OptionQuote) where
  parseJSON = withObject "OptionLatestQuotes" $ \o -> OptionLatest <$> o .: "quotes"
instance FromJSON (OptionLatest OptionTrade) where
  parseJSON = withObject "OptionLatestTrades" $ \o -> OptionLatest <$> o .: "trades"

-- | Both snapshots and chains wrap their contract map and require a cursor.
-- The @next_page_token@ key is required. Null ends pagination. A nonempty
-- string continues. An empty string fails decoding.
data OptionSnapshots
  = -- | Contract snapshots with an optional continuation.
    OptionSnapshots
      { optionSnapshotMap :: Map Text OptionSnapshot -- ^ Snapshots indexed by contract symbol.
      , optionNextToken :: Maybe PageToken -- ^ Continuation cursor, absent when the result is complete.
      }
  deriving (Eq, Show)
instance FromJSON OptionSnapshots where
  parseJSON = withObject "OptionSnapshots" $ \o -> OptionSnapshots <$> o .: "snapshots" <*> cursor o

-- | Volume and trade count are integral. The timestamp starts the interval.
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
data OptionBar
  = -- | Aggregate option trades for one interval.
    OptionBar
      { optionBarTime :: UTCTime -- ^ Start of this bar in UTC. RFC 3339 input with at most nine fractional digits.
      , optionBarOpen :: Scientific -- ^ Provider-reported opening price for the interval.
      , optionBarHigh :: Scientific -- ^ Provider-reported high price for the interval.
      , optionBarLow :: Scientific -- ^ Provider-reported low price for the interval.
      , optionBarClose :: Scientific -- ^ Provider-reported closing price for the interval.
      , optionBarVolume :: Int64 -- ^ Volume in contracts.
      , optionBarTradeCount :: Int64 -- ^ Number of reported trades.
      , optionBarVwap :: Scientific -- ^ Volume-weighted average price for the interval.
      }
  deriving (Eq, Show)
instance FromJSON OptionBar where
  parseJSON = withObject "OptionBar" $ \o ->
    OptionBar <$> timestamp o <*> o .: "o" <*> o .: "h" <*> o .: "l"
              <*> o .: "c" <*> o .: "v" <*> o .: "n" <*> o .: "vw"

-- | Each option trade carries a single condition string.
-- The REST decoder permits negative prices. The stream decoder
-- rejects them. Validate prices before relying on REST observations.
data OptionTrade
  = -- | One reported contract execution.
    OptionTrade
      { optionTradeTime :: UTCTime -- ^ UTC timestamp of the observation. RFC 3339 input with at most nine fractional digits.
      , optionTradeExchange :: Text -- ^ Exchange or venue associated with the observation.
      , optionTradePrice :: Scientific -- ^ Execution price.
      , optionTradeSize :: Word32 -- ^ Quantity executed in contracts.
      , optionTradeCondition :: Text -- ^ Condition code supplied by the feed.
      }
  deriving (Eq, Show)
instance FromJSON OptionTrade where
  parseJSON = withObject "OptionTrade" $ \o ->
    OptionTrade <$> timestamp o <*> o .: "x" <*> o .: "p" <*> o .: "s" <*> o .: "c"

-- | Best bid and ask, with a venue for each side and one condition string.
-- The REST decoder permits negative prices. The stream decoder
-- rejects them. Validate prices before relying on REST observations.
data OptionQuote
  = -- | Quote for one option contract.
    OptionQuote
      { optionQuoteTime :: UTCTime -- ^ UTC timestamp of the observation. RFC 3339 input with at most nine fractional digits.
      , optionBidExchange :: Text -- ^ Venue quoting the bid.
      , optionBidPrice :: Scientific -- ^ Quoted buying price.
      , optionBidSize :: Word32 -- ^ Quantity available at the bid in contracts.
      , optionAskExchange :: Text -- ^ Venue quoting the ask.
      , optionAskPrice :: Scientific -- ^ Quoted selling price.
      , optionAskSize :: Word32 -- ^ Quantity available at the ask in contracts.
      , optionQuoteCondition :: Text -- ^ Condition code supplied by the feed.
      }
  deriving (Eq, Show)
instance FromJSON OptionQuote where
  parseJSON = withObject "OptionQuote" $ \o ->
    OptionQuote <$> timestamp o <*> o .: "bx" <*> o .: "bp" <*> o .: "bs"
                <*> o .: "ax" <*> o .: "ap" <*> o .: "as" <*> o .: "c"

-- | When Greeks are reported all five sensitivities are required.
data Greeks
  = -- | Sensitivities supplied with an option snapshot.
    Greeks
      { delta :: Scientific -- ^ Price sensitivity to the underlying price.
      , gamma :: Scientific -- ^ Sensitivity of delta to the underlying price.
      , theta :: Scientific -- ^ Price sensitivity to time decay.
      , vega :: Scientific -- ^ Price sensitivity to implied volatility.
      , rho :: Scientific -- ^ Price sensitivity to interest rates.
      }
  deriving (Eq, Show)
instance FromJSON Greeks where
  parseJSON = withObject "Greeks" $ \o ->
    Greeks <$> o .: "delta" <*> o .: "gamma" <*> o .: "theta" <*> o .: "vega" <*> o .: "rho"

-- | Every component is independently optional, including implied volatility.
-- Explicit nulls are invalid. An empty object is a valid snapshot.
-- Missing Greeks or implied volatility alone do not prove a denial.
-- Calculation can depend on nonzero quote sides, a recent underlying SIP
-- trade, time to expiry and a valid implied volatility solution.
data OptionSnapshot
  = -- | Available observations and risk measures for one contract.
    OptionSnapshot
      { optionLatestTrade :: Maybe OptionTrade -- ^ Most recent available trade.
      , optionLatestQuote :: Maybe OptionQuote -- ^ Most recent available quote.
      , optionMinuteBar :: Maybe OptionBar -- ^ Most recent available one-minute bar.
      , optionDailyBar :: Maybe OptionBar -- ^ Available daily bar.
      , optionPrevDailyBar :: Maybe OptionBar -- ^ Previous trading day's bar.
      , optionGreeks :: Maybe Greeks -- ^ Risk sensitivities, when supplied.
      , impliedVolatility :: Maybe Scientific -- ^ Volatility implied by the option price, as supplied.
      }
  deriving (Eq, Show)
instance FromJSON OptionSnapshot where
  parseJSON = withObject "OptionSnapshot" $ \o ->
    OptionSnapshot <$> o .:! "latestTrade" <*> o .:! "latestQuote" <*> o .:! "minuteBar"
                   <*> o .:! "dailyBar" <*> o .:! "prevDailyBar"
                   <*> o .:! "greeks" <*> o .:! "impliedVolatility"
