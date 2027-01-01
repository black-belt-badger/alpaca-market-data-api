{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Crypto v1beta3. Supply raw pairs such as @KIP/USD@, and encode each
-- query value once in the transport. History has no feed or currency key.
-- Missing pairs can be absent from any response map.
--
-- An RFC 3339 offset can move a decoded instant outside UTC years
-- 0000–9999. Successful response decoding need not make a timestamp
-- a valid request bound. Check the result of the request builder.
module Alpaca.MarketData.Crypto
  ( CryptoLocation (..)
    -- * History
  , cryptoBarsWith, cryptoTradesWith, cryptoQuotesWith, CryptoPage (..)
    -- * Current observations
  , cryptoLatestBars, cryptoLatestTrades, cryptoLatestQuotes
  , cryptoLatestOrderbooks, cryptoSnapshots, CryptoLatest (..)
    -- * Rows
  , CryptoBar (..), CryptoTrade (..), TakerSide (..), CryptoQuote (..)
  , Orderbook (..), BookLevel (..), CryptoSnapshot (..)
    -- * Original multi-asset page interface
  , cryptoBars, cryptoTrades, cryptoQuotes
  ) where

import Data.Aeson (FromJSON (..), Key, Value, withObject, withText, (.:), (.:!))
import Data.Aeson.Types (Parser)
import Data.Int (Int64)
import Data.Map.Strict (Map)
import Data.Scientific (Scientific)
import Data.Text (Text)
import Data.Time (UTCTime)
import Alpaca.Endpoint (Endpoint)
import Alpaca.MarketData.Common
import Alpaca.MarketData.Internal
import Alpaca.MarketData.Time (timestamp)
import Alpaca.Models (PageToken)

-- | The REST schema labels 'Us' Alpaca US and 'Us1' and 'Eu1' Kraken
-- US and EU. The history guide describes Alpaca-only sourcing. Stream
-- assignments may change. Treat these as location selectors without a
-- guarantee of provenance.
-- 'Us2' and 'Bs1' are schema values with unconfirmed service availability.
data CryptoLocation
  = Us -- ^ Select the @us@ location.
  | Us1 -- ^ Select the @us-1@ location.
  | Us2 -- ^ Select the @us-2@ location.
  | Eu1 -- ^ Select the @eu-1@ location.
  | Bs1 -- ^ Select the @bs-1@ location.
  deriving (Eq, Show)

locationText :: CryptoLocation -> Text
locationText Us = "us"
locationText Us1 = "us-1"
locationText Us2 = "us-2"
locationText Eu1 = "eu-1"
locationText Bs1 = "bs-1"

crypto :: CryptoLocation -> [Text] -> [(Text, Text)] -> Endpoint () a
crypto location suffix = get (["v1beta3","crypto",locationText location] ++ suffix)

history :: CryptoLocation -> Text -> HistoryQuery -> Maybe Timeframe
        -> Either Text (Endpoint () a)
history loc kind q frame = crypto loc [kind] <$> historyParameters Nothing q frame

-- | Aggregates for one or more pairs. Limit 1–10,000 across all pairs.
-- See t'HistoryQuery' for symbol, range, page and cursor failures.
cryptoBarsWith :: CryptoLocation -> HistoryQuery -> Timeframe
               -> Either Text (Endpoint () (CryptoPage CryptoBar))
cryptoBarsWith loc q frame = history loc "bars" q (Just frame)

-- | Prints with trade IDs, fractional sizes and taker sides.
-- See t'HistoryQuery' for symbol, range, page and cursor failures.
cryptoTradesWith :: CryptoLocation -> HistoryQuery -> Either Text (Endpoint () (CryptoPage CryptoTrade))
cryptoTradesWith loc q = history loc "trades" q Nothing

-- | Best bid and ask history. Coverage can start at different dates by location.
-- See t'HistoryQuery' for symbol, range, page and cursor failures.
cryptoQuotesWith :: CryptoLocation -> HistoryQuery -> Either Text (Endpoint () (CryptoPage CryptoQuote))
cryptoQuotesWith loc q = history loc "quotes" q Nothing

-- | Original bars interface. Use 'cryptoBarsWith' for date bounds and required statistics.
cryptoBars :: CryptoLocation -> MarketQuery -> Timeframe -> Either Text (Endpoint () BarsPage)
cryptoBars loc q frame = history loc "bars" (fromMarketQuery q) (Just frame)

-- | Original trades interface. See 'cryptoTradesWith' for strict crypto rows.
cryptoTrades :: CryptoLocation -> MarketQuery -> Either Text (Endpoint () TradesPage)
cryptoTrades loc q = history loc "trades" (fromMarketQuery q) Nothing

-- | Original quotes interface. See 'cryptoQuotesWith' for date bounds.
cryptoQuotes :: CryptoLocation -> MarketQuery -> Either Text (Endpoint () QuotesPage)
cryptoQuotes loc q = history loc "quotes" (fromMarketQuery q) Nothing

latest :: [Text] -> CryptoLocation -> [Text] -> Either Text (Endpoint () (CryptoLatest a))
latest suffix loc pairs = do
  symbols <- symbolsValue Nothing pairs
  pure (crypto loc suffix [("symbols",symbols)])

-- | Most recent minute bar for each available pair.
-- Return 'Left' for no pairs, empty names, commas, whitespace or controls.
cryptoLatestBars :: CryptoLocation -> [Text] -> Either Text (Endpoint () (CryptoLatest CryptoBar))
cryptoLatestBars = latest ["latest","bars"]

-- | Most recent trade for each available pair.
-- Return 'Left' for no pairs, empty names, commas, whitespace or controls.
cryptoLatestTrades :: CryptoLocation -> [Text] -> Either Text (Endpoint () (CryptoLatest CryptoTrade))
cryptoLatestTrades = latest ["latest","trades"]

-- | Most recent best bid and ask for each available pair.
-- Return 'Left' for no pairs, empty names, commas, whitespace or controls.
cryptoLatestQuotes :: CryptoLocation -> [Text] -> Either Text (Endpoint () (CryptoLatest CryptoQuote))
cryptoLatestQuotes = latest ["latest","quotes"]

-- | Most recent order book for each available pair, including both sides.
-- Return 'Left' for no pairs, empty names, commas, whitespace or controls.
cryptoLatestOrderbooks :: CryptoLocation -> [Text] -> Either Text (Endpoint () (CryptoLatest Orderbook))
cryptoLatestOrderbooks = latest ["latest","orderbooks"]

-- | Latest observations and bars. This route has no pagination.
-- Return 'Left' for no pairs, empty names, commas, whitespace or controls.
cryptoSnapshots :: CryptoLocation -> [Text] -> Either Text (Endpoint () (CryptoLatest CryptoSnapshot))
cryptoSnapshots = latest ["snapshots"]

-- | Grouped history. Feed 'cryptoPageToken' to 'nextHistoryPage' even
-- when the map is empty. A null token is the only end marker.
-- The @next_page_token@ key is required. Null ends pagination. A nonempty
-- string continues. An empty string fails decoding.
data CryptoPage a
  = -- | Historical observations grouped by currency pair.
    CryptoPage
      { cryptoRows :: Map Text [a] -- ^ Array order within each symbol. Map traversal uses key order.
      , cryptoPageToken :: Maybe PageToken -- ^ Opaque cursor for the next request with the same filters.
      }
  deriving (Eq, Show)

parsePage :: FromJSON a => Key -> Value -> Parser (CryptoPage a)
parsePage key = withObject "CryptoPage" $ \o -> CryptoPage <$> o .: key <*> cursor o

instance FromJSON (CryptoPage CryptoBar) where
  parseJSON = parsePage "bars"
instance FromJSON (CryptoPage CryptoTrade) where
  parseJSON = parsePage "trades"
instance FromJSON (CryptoPage CryptoQuote) where
  parseJSON = parsePage "quotes"

-- | At most one observation or snapshot per pair, under the route's named key.
newtype CryptoLatest a
  = -- | Latest available values keyed by pair.
    CryptoLatest
      { cryptoValues :: Map Text a -- ^ Latest observations keyed by currency pair.
      }
  deriving (Eq, Show)

parseLatest :: FromJSON a => Key -> Value -> Parser (CryptoLatest a)
parseLatest key = withObject "CryptoLatest" $ \o -> CryptoLatest <$> o .: key

instance FromJSON (CryptoLatest CryptoBar) where
  parseJSON = parseLatest "bars"
instance FromJSON (CryptoLatest CryptoTrade) where
  parseJSON = parseLatest "trades"
instance FromJSON (CryptoLatest CryptoQuote) where
  parseJSON = parseLatest "quotes"
instance FromJSON (CryptoLatest Orderbook) where
  parseJSON = parseLatest "orderbooks"
instance FromJSON (CryptoLatest CryptoSnapshot) where
  parseJSON = parseLatest "snapshots"

-- | A midpoint-derived bar can have zero trades. Volume can be fractional.
-- Crypto bars can combine quote midpoints and trades. Even with positive
-- volume, highs and lows need not be execution prices.
-- These REST fields accept negative numbers within their types. Decoding
-- alone does not establish nonnegative OHLC, volume, count or VWAP.
data CryptoBar
  = -- | Aggregate observations for one pair and interval.
    CryptoBar
      { cryptoBarTime :: UTCTime -- ^ Start of this bar in UTC. RFC 3339 input with at most nine fractional digits.
      , cryptoBarOpen :: Scientific -- ^ Provider-reported opening price for the interval.
      , cryptoBarHigh :: Scientific -- ^ Provider-reported high price for the interval.
      , cryptoBarLow :: Scientific -- ^ Provider-reported low price for the interval.
      , cryptoBarClose :: Scientific -- ^ Provider-reported closing price for the interval.
      , cryptoBarVolume :: Scientific -- ^ Volume in the base asset.
      , cryptoBarTradeCount :: Int64 -- ^ Number of reported trades.
      , cryptoBarVwap :: Scientific -- ^ Volume-weighted average price for the interval.
      }
  deriving (Eq, Show)

instance FromJSON CryptoBar where
  parseJSON = withObject "CryptoBar" $ \o ->
    CryptoBar <$> timestamp o <*> o .: "o" <*> o .: "h" <*> o .: "l"
              <*> o .: "c" <*> o .: "v" <*> o .: "n" <*> o .: "vw"

-- | Buyer (@B@), seller (@S@) or explicitly unknown (@-@).
-- Other labels fail the REST trade row. The stream retains unfamiliar text.
data TakerSide
  = Buyer -- ^ The buyer took liquidity.
  | Seller -- ^ The seller took liquidity.
  | UnknownSide -- ^ The reported taker side is unknown.
  deriving (Eq, Show)
instance FromJSON TakerSide where
  parseJSON = withText "TakerSide" $ \side -> case side of
    "B" -> pure Buyer
    "S" -> pure Seller
    "-" -> pure UnknownSide
    _ -> fail "invalid taker side"

-- | A print with the provider's 64-bit identifier and taker side.
-- REST permits negative prices and sizes. The stream rejects them.
data CryptoTrade
  = -- | One execution with its taker side.
    CryptoTrade
      { cryptoTradeTime :: UTCTime -- ^ UTC timestamp of the observation. RFC 3339 input with at most nine fractional digits.
      , cryptoTradeId :: Int64 -- ^ Execution identifier assigned by the provider or venue.
      , cryptoTradePrice :: Scientific -- ^ Execution price.
      , cryptoTradeSize :: Scientific -- ^ Quantity executed in the base asset.
      , cryptoTradeSide :: TakerSide -- ^ Side taking liquidity in this execution.
      }
  deriving (Eq, Show)
instance FromJSON CryptoTrade where
  parseJSON = withObject "CryptoTrade" $ \o ->
    CryptoTrade <$> timestamp o <*> o .: "i" <*> o .: "p" <*> o .: "s" <*> o .: "tks"

-- | Bid and ask sizes are expressed in the base asset.
-- REST permits negative prices and sizes. The stream rejects them.
data CryptoQuote
  = -- | Bid and ask for a pair at the observation time.
    CryptoQuote
      { cryptoQuoteTime :: UTCTime -- ^ UTC timestamp of the observation. RFC 3339 input with at most nine fractional digits.
      , cryptoBidPrice :: Scientific -- ^ Quoted buying price.
      , cryptoBidSize :: Scientific -- ^ Quantity available at the bid in the base asset.
      , cryptoAskPrice :: Scientific -- ^ Quoted selling price.
      , cryptoAskSize :: Scientific -- ^ Quantity available at the ask in the base asset.
      }
  deriving (Eq, Show)
instance FromJSON CryptoQuote where
  parseJSON = withObject "CryptoQuote" $ \o ->
    CryptoQuote <$> timestamp o <*> o .: "bp" <*> o .: "bs" <*> o .: "ap" <*> o .: "as"

-- | Price and size at one book level.
-- REST decoding permits negative price or size. Stream levels reject both.
data BookLevel
  = -- | Price and quantity at one level.
    BookLevel
      { levelPrice :: Scientific -- ^ Price of this level in the quote currency.
      , levelSize :: Scientific -- ^ Quantity available at this price.
      }
  deriving (Eq, Show)
instance FromJSON BookLevel where
  parseJSON = withObject "BookLevel" $ \o -> BookLevel <$> o .: "p" <*> o .: "s"

-- | Both arrays are required. Preserve empty sides and the order of levels.
-- Validate the sign of each price and size before using this REST snapshot.
data Orderbook
  = -- | Bid and ask levels for a single pair.
    Orderbook
      { bookTime :: UTCTime -- ^ UTC time of the book snapshot. RFC 3339, at most nine fractional digits.
      , bookBids :: [BookLevel] -- ^ Buy levels keyed or listed by price.
      , bookAsks :: [BookLevel] -- ^ Sell levels keyed or listed by price.
      }
  deriving (Eq, Show)
instance FromJSON Orderbook where
  parseJSON = withObject "Orderbook" $ \o -> Orderbook <$> timestamp o <*> o .: "b" <*> o .: "a"

-- | Components may be absent. A present component must be a complete row.
-- Known component keys may be absent. An explicit JSON null fails.
data CryptoSnapshot
  = -- | Available trades, quotes and bars for one pair.
    CryptoSnapshot
      { cryptoLatestTrade :: Maybe CryptoTrade -- ^ Most recent available trade.
      , cryptoLatestQuote :: Maybe CryptoQuote -- ^ Most recent available quote.
      , cryptoMinuteBar :: Maybe CryptoBar -- ^ Most recent available one-minute bar.
      , cryptoDailyBar :: Maybe CryptoBar -- ^ Available daily bar.
      , cryptoPrevDailyBar :: Maybe CryptoBar -- ^ Previous trading day's bar.
      }
  deriving (Eq, Show)
instance FromJSON CryptoSnapshot where
  parseJSON = withObject "CryptoSnapshot" $ \o ->
    CryptoSnapshot <$> o .:! "latestTrade" <*> o .:! "latestQuote" <*> o .:! "minuteBar"
                   <*> o .:! "dailyBar" <*> o .:! "prevDailyBar"
