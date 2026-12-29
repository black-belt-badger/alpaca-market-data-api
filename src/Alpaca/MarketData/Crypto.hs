{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Crypto v1beta3. Supply raw pairs such as @KIP/USD@, and encode each
-- query value once in the transport. History has no feed or currency key.
-- Missing pairs can be absent from any response map.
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

-- | 'Us' selects Alpaca US, 'Us1' and 'Eu1' Kraken US and EU respectively.
-- 'Us2' and 'Bs1' are schema values with unconfirmed service availability.
data CryptoLocation = Us | Us1 | Us2 | Eu1 | Bs1 deriving (Eq, Show)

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
cryptoBarsWith :: CryptoLocation -> HistoryQuery -> Timeframe
               -> Either Text (Endpoint () (CryptoPage CryptoBar))
cryptoBarsWith loc q frame = history loc "bars" q (Just frame)

-- | Prints with trade IDs, fractional sizes and taker sides.
cryptoTradesWith :: CryptoLocation -> HistoryQuery -> Either Text (Endpoint () (CryptoPage CryptoTrade))
cryptoTradesWith loc q = history loc "trades" q Nothing

-- | Best bid and ask history. Coverage can start at different dates by location.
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
cryptoLatestBars :: CryptoLocation -> [Text] -> Either Text (Endpoint () (CryptoLatest CryptoBar))
cryptoLatestBars = latest ["latest","bars"]

-- | Most recent trade for each available pair.
cryptoLatestTrades :: CryptoLocation -> [Text] -> Either Text (Endpoint () (CryptoLatest CryptoTrade))
cryptoLatestTrades = latest ["latest","trades"]

-- | Most recent best bid and ask for each available pair.
cryptoLatestQuotes :: CryptoLocation -> [Text] -> Either Text (Endpoint () (CryptoLatest CryptoQuote))
cryptoLatestQuotes = latest ["latest","quotes"]

-- | Most recent order book for each available pair, including both sides.
cryptoLatestOrderbooks :: CryptoLocation -> [Text] -> Either Text (Endpoint () (CryptoLatest Orderbook))
cryptoLatestOrderbooks = latest ["latest","orderbooks"]

-- | Latest observations and bars. This route has no pagination.
cryptoSnapshots :: CryptoLocation -> [Text] -> Either Text (Endpoint () (CryptoLatest CryptoSnapshot))
cryptoSnapshots = latest ["snapshots"]

-- | Grouped history. Feed 'cryptoPageToken' to 'nextHistoryPage' even
-- when the map is empty. A null token is the only end marker.
data CryptoPage a = CryptoPage
  { cryptoRows :: Map Text [a]
  , cryptoPageToken :: Maybe PageToken
  } deriving (Eq, Show)

parsePage :: FromJSON a => Key -> Value -> Parser (CryptoPage a)
parsePage key = withObject "CryptoPage" $ \o -> CryptoPage <$> o .: key <*> cursor o

instance FromJSON (CryptoPage CryptoBar) where
  parseJSON = parsePage "bars"
instance FromJSON (CryptoPage CryptoTrade) where
  parseJSON = parsePage "trades"
instance FromJSON (CryptoPage CryptoQuote) where
  parseJSON = parsePage "quotes"

-- | At most one observation or snapshot per pair, under the route's named key.
newtype CryptoLatest a = CryptoLatest { cryptoValues :: Map Text a } deriving (Eq, Show)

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
data CryptoBar = CryptoBar
  { cryptoBarTime :: UTCTime
  , cryptoBarOpen :: Scientific
  , cryptoBarHigh :: Scientific
  , cryptoBarLow :: Scientific
  , cryptoBarClose :: Scientific
  , cryptoBarVolume :: Scientific
  , cryptoBarTradeCount :: Int64
  , cryptoBarVwap :: Scientific
  } deriving (Eq, Show)

instance FromJSON CryptoBar where
  parseJSON = withObject "CryptoBar" $ \o ->
    CryptoBar <$> timestamp o <*> o .: "o" <*> o .: "h" <*> o .: "l"
              <*> o .: "c" <*> o .: "v" <*> o .: "n" <*> o .: "vw"

-- | Buyer (@B@), seller (@S@) or explicitly unknown (@-@).
data TakerSide = Buyer | Seller | UnknownSide deriving (Eq, Show)
instance FromJSON TakerSide where
  parseJSON = withText "TakerSide" $ \side -> case side of
    "B" -> pure Buyer
    "S" -> pure Seller
    "-" -> pure UnknownSide
    _ -> fail "invalid taker side"

-- | A print with the provider's 64-bit identifier and taker side.
data CryptoTrade = CryptoTrade
  { cryptoTradeTime :: UTCTime
  , cryptoTradeId :: Int64
  , cryptoTradePrice :: Scientific
  , cryptoTradeSize :: Scientific
  , cryptoTradeSide :: TakerSide
  } deriving (Eq, Show)
instance FromJSON CryptoTrade where
  parseJSON = withObject "CryptoTrade" $ \o ->
    CryptoTrade <$> timestamp o <*> o .: "i" <*> o .: "p" <*> o .: "s" <*> o .: "tks"

-- | Bid and ask sizes are expressed in the base asset.
data CryptoQuote = CryptoQuote
  { cryptoQuoteTime :: UTCTime
  , cryptoBidPrice :: Scientific
  , cryptoBidSize :: Scientific
  , cryptoAskPrice :: Scientific
  , cryptoAskSize :: Scientific
  } deriving (Eq, Show)
instance FromJSON CryptoQuote where
  parseJSON = withObject "CryptoQuote" $ \o ->
    CryptoQuote <$> timestamp o <*> o .: "bp" <*> o .: "bs" <*> o .: "ap" <*> o .: "as"

-- | Price and size at one book level.
data BookLevel = BookLevel { levelPrice :: Scientific, levelSize :: Scientific }
  deriving (Eq, Show)
instance FromJSON BookLevel where
  parseJSON = withObject "BookLevel" $ \o -> BookLevel <$> o .: "p" <*> o .: "s"

-- | Both arrays are required. Preserve empty sides and the order of levels.
data Orderbook = Orderbook
  { bookTime :: UTCTime
  , bookBids :: [BookLevel]
  , bookAsks :: [BookLevel]
  } deriving (Eq, Show)
instance FromJSON Orderbook where
  parseJSON = withObject "Orderbook" $ \o -> Orderbook <$> timestamp o <*> o .: "b" <*> o .: "a"

-- | Components may be absent. A present component must be a complete row.
data CryptoSnapshot = CryptoSnapshot
  { cryptoLatestTrade :: Maybe CryptoTrade
  , cryptoLatestQuote :: Maybe CryptoQuote
  , cryptoMinuteBar :: Maybe CryptoBar
  , cryptoDailyBar :: Maybe CryptoBar
  , cryptoPrevDailyBar :: Maybe CryptoBar
  } deriving (Eq, Show)
instance FromJSON CryptoSnapshot where
  parseJSON = withObject "CryptoSnapshot" $ \o ->
    CryptoSnapshot <$> o .:! "latestTrade" <*> o .:! "latestQuote" <*> o .:! "minuteBar"
                   <*> o .:! "dailyBar" <*> o .:! "prevDailyBar"
