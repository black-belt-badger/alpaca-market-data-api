{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Options v1beta1. Supply up to 100 contract symbols, or a single
-- underlying for 'optionChain'. For Basic, end history at least 15 minutes
-- ago and select 'Indicative' explicitly for latest values and snapshots.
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

-- | Aggregates for up to 100 contracts. Limit 1–10,000 rows across contracts.
optionBarsWith :: HistoryQuery -> Timeframe -> Either Text (Endpoint () (OptionPage OptionBar))
optionBarsWith q frame = history "bars" q (Just frame)

-- | Historical trades grouped by contract. History has no feed parameter.
optionTradesWith :: HistoryQuery -> Either Text (Endpoint () (OptionPage OptionTrade))
optionTradesWith q = history "trades" q Nothing

-- | Original bars interface. Use 'optionBarsWith' for date bounds and response currency.
optionBars :: MarketQuery -> Timeframe -> Either Text (Endpoint () BarsPage)
optionBars q frame = history "bars" (fromMarketQuery q) (Just frame)

-- | Original trades interface. Use 'optionTradesWith' for strict option rows.
optionTrades :: MarketQuery -> Either Text (Endpoint () TradesPage)
optionTrades q = history "trades" (fromMarketQuery q) Nothing

-- | The free 'Indicative' feed has modified quotes and delayed trades.
-- 'Opra' requires entitlement. Omitting the feed leaves selection to Alpaca.
data OptionFeed = Indicative | Opra deriving (Eq, Show)

feedText :: OptionFeed -> Text
feedText Indicative = "indicative"
feedText Opra = "opra"

latest :: Text -> [Text] -> Maybe OptionFeed -> Either Text (Endpoint () (OptionLatest a))
latest kind contracts feed = do
  symbols <- symbolsValue (Just 100) contracts
  pure $ options [kind,"latest"] (("symbols",symbols) : optional "feed" (feedText <$> feed))

-- | Most recent quote per available contract.
optionLatestQuotes :: [Text] -> Maybe OptionFeed -> Either Text (Endpoint () (OptionLatest OptionQuote))
optionLatestQuotes = latest "quotes"

-- | Most recent trade per available contract.
optionLatestTrades :: [Text] -> Maybe OptionFeed -> Either Text (Endpoint () (OptionLatest OptionTrade))
optionLatestTrades = latest "trades"

-- | Filters common to snapshots and chains. The inclusive update bound
-- applies to either tick. The limit is 1–1,000 per page, default 100.
data SnapshotQuery = SnapshotQuery
  { snapshotFeed :: Maybe OptionFeed
  , snapshotUpdatedSince :: Maybe Bound
  , snapshotLimit :: Maybe Int
  , snapshotPageToken :: Maybe PageToken
  } deriving (Eq, Show)

-- | Omit optional parameters. Set 'snapshotFeed' explicitly for Basic.
defaultSnapshotQuery :: SnapshotQuery
defaultSnapshotQuery = SnapshotQuery Nothing Nothing Nothing Nothing

-- | Continue either snapshot operation even if the contract map is empty.
-- Keep the same contracts or underlying and chain filters. Check for cycles.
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

-- | Latest observations for a selection of contract symbols.
optionSnapshots :: [Text] -> SnapshotQuery -> Either Text (Endpoint () OptionSnapshots)
optionSnapshots contracts q = do
  symbols <- symbolsValue (Just 100) contracts
  params <- snapshotParameters q
  pure $ options ["snapshots"] (("symbols",symbols) : params)

-- | Restrict a chain to calls or puts.
data OptionType = Call | Put deriving (Eq, Show)

-- | Chain-only filters. Strike and expiration ranges include both ends.
-- An exact expiration must satisfy any supplied range.
data ChainFilters = ChainFilters
  { chainType :: Maybe OptionType
  , strikePriceGte :: Maybe Scientific
  , strikePriceLte :: Maybe Scientific
  , expirationDate :: Maybe Day
  , expirationDateGte :: Maybe Day
  , expirationDateLte :: Maybe Day
  , rootSymbol :: Maybe Text
  } deriving (Eq, Show)

-- | No restrictions beyond the underlying and t'SnapshotQuery'.
defaultChainFilters :: ChainFilters
defaultChainFilters = ChainFilters Nothing Nothing Nothing Nothing Nothing Nothing Nothing

-- | A single underlying is one unescaped path segment. Root symbol is an
-- independent query filter. Each response map key identifies a contract.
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
data OptionTick = OptionTradeTick | OptionQuoteTick deriving (Eq, Show)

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
newtype OptionConditions = OptionConditions { optionConditions :: Map Text Text } deriving (Eq, Show)
instance FromJSON OptionConditions where
  parseJSON value = OptionConditions <$> parseJSON value

-- | Bare map from a case-sensitive exchange code to the venue name.
newtype OptionExchanges = OptionExchanges { optionExchanges :: Map Text Text } deriving (Eq, Show)
instance FromJSON OptionExchanges where
  parseJSON value = OptionExchanges <$> parseJSON value

-- | History by contract, with optional currency. Supply 'optionPageToken'
-- to 'nextHistoryPage' even when the map is empty.
data OptionPage a = OptionPage
  { optionRows :: Map Text [a]
  , optionPageToken :: Maybe PageToken
  , optionCurrency :: Maybe Text
  } deriving (Eq, Show)

parsePage :: FromJSON a => Key -> Value -> Parser (OptionPage a)
parsePage key = withObject "OptionPage" $ \o ->
  OptionPage <$> o .: key <*> cursor o <*> o .:! "currency"

instance FromJSON (OptionPage OptionBar) where
  parseJSON = parsePage "bars"
instance FromJSON (OptionPage OptionTrade) where
  parseJSON = parsePage "trades"

-- | One tick per returned contract. Unavailable contracts may be omitted.
newtype OptionLatest a = OptionLatest { optionValues :: Map Text a } deriving (Eq, Show)
instance FromJSON (OptionLatest OptionQuote) where
  parseJSON = withObject "OptionLatestQuotes" $ \o -> OptionLatest <$> o .: "quotes"
instance FromJSON (OptionLatest OptionTrade) where
  parseJSON = withObject "OptionLatestTrades" $ \o -> OptionLatest <$> o .: "trades"

-- | Both snapshots and chains wrap their contract map and require a cursor.
data OptionSnapshots = OptionSnapshots
  { optionSnapshotMap :: Map Text OptionSnapshot
  , optionNextToken :: Maybe PageToken
  } deriving (Eq, Show)
instance FromJSON OptionSnapshots where
  parseJSON = withObject "OptionSnapshots" $ \o -> OptionSnapshots <$> o .: "snapshots" <*> cursor o

-- | Volume and trade count are integral. The timestamp starts the interval.
data OptionBar = OptionBar
  { optionBarTime :: UTCTime
  , optionBarOpen :: Scientific
  , optionBarHigh :: Scientific
  , optionBarLow :: Scientific
  , optionBarClose :: Scientific
  , optionBarVolume :: Int64
  , optionBarTradeCount :: Int64
  , optionBarVwap :: Scientific
  } deriving (Eq, Show)
instance FromJSON OptionBar where
  parseJSON = withObject "OptionBar" $ \o ->
    OptionBar <$> timestamp o <*> o .: "o" <*> o .: "h" <*> o .: "l"
              <*> o .: "c" <*> o .: "v" <*> o .: "n" <*> o .: "vw"

-- | Each option trade carries a single condition string.
data OptionTrade = OptionTrade
  { optionTradeTime :: UTCTime
  , optionTradeExchange :: Text
  , optionTradePrice :: Scientific
  , optionTradeSize :: Word32
  , optionTradeCondition :: Text
  } deriving (Eq, Show)
instance FromJSON OptionTrade where
  parseJSON = withObject "OptionTrade" $ \o ->
    OptionTrade <$> timestamp o <*> o .: "x" <*> o .: "p" <*> o .: "s" <*> o .: "c"

-- | Best bid and ask, with a venue for each side and one condition string.
data OptionQuote = OptionQuote
  { optionQuoteTime :: UTCTime
  , optionBidExchange :: Text
  , optionBidPrice :: Scientific
  , optionBidSize :: Word32
  , optionAskExchange :: Text
  , optionAskPrice :: Scientific
  , optionAskSize :: Word32
  , optionQuoteCondition :: Text
  } deriving (Eq, Show)
instance FromJSON OptionQuote where
  parseJSON = withObject "OptionQuote" $ \o ->
    OptionQuote <$> timestamp o <*> o .: "bx" <*> o .: "bp" <*> o .: "bs"
                <*> o .: "ax" <*> o .: "ap" <*> o .: "as" <*> o .: "c"

-- | When Greeks are reported all five sensitivities are required.
data Greeks = Greeks
  { delta :: Scientific, gamma :: Scientific, theta :: Scientific
  , vega :: Scientific, rho :: Scientific
  } deriving (Eq, Show)
instance FromJSON Greeks where
  parseJSON = withObject "Greeks" $ \o ->
    Greeks <$> o .: "delta" <*> o .: "gamma" <*> o .: "theta" <*> o .: "vega" <*> o .: "rho"

-- | Every component is independently optional, including implied volatility.
-- Explicit nulls are invalid. An empty object is a valid snapshot.
data OptionSnapshot = OptionSnapshot
  { optionLatestTrade :: Maybe OptionTrade
  , optionLatestQuote :: Maybe OptionQuote
  , optionMinuteBar :: Maybe OptionBar
  , optionDailyBar :: Maybe OptionBar
  , optionPrevDailyBar :: Maybe OptionBar
  , optionGreeks :: Maybe Greeks
  , impliedVolatility :: Maybe Scientific
  } deriving (Eq, Show)
instance FromJSON OptionSnapshot where
  parseJSON = withObject "OptionSnapshot" $ \o ->
    OptionSnapshot <$> o .:! "latestTrade" <*> o .:! "latestQuote" <*> o .:! "minuteBar"
                   <*> o .:! "dailyBar" <*> o .:! "prevDailyBar"
                   <*> o .:! "greeks" <*> o .:! "impliedVolatility"
