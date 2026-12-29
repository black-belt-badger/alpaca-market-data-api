{-# LANGUAGE OverloadedStrings #-}

-- | Stock activity and stock or crypto movers. Results are ordered lists,
-- without pagination. A ranking does not grant access to its source feed.
module Alpaca.MarketData.Screener
  ( Ranking (..), mostActives, MostActives (..), MostActive (..)
  , MarketType (..), movers, Movers (..), Mover (..)
  ) where

import Data.Aeson (FromJSON (..), withObject, withText, (.:))
import Data.Int (Int64)
import Data.Scientific (Scientific)
import Data.Text (Text)
import Data.Time (UTCTime)
import Alpaca.Endpoint (Endpoint)
import Alpaca.MarketData.Internal (get, optional, shown)
import Alpaca.MarketData.Time (timestampAt)

-- | Rank stocks by cumulative trading volume or by the number of trades.
data Ranking = ByVolume | ByTrades deriving (Eq, Show)

-- | Which daily price changes to rank.
data MarketType = Stocks | Crypto deriving (Eq, Show)
instance FromJSON MarketType where
  parseJSON = withText "MarketType" $ \market -> case market of
    "stocks" -> pure Stocks
    "crypto" -> pure Crypto
    _ -> fail "invalid screener market"

top :: Int -> Maybe Int -> Either Text [(Text, Text)]
top cap (Just n)
  | n >= 1 && n <= cap = Right [("top",shown n)]
  | otherwise = Left ("top must be 1.." <> shown cap)
top _ Nothing = Right []

-- | Up to 100 stocks. Omitting both filters selects ten ranked by volume.
mostActives :: Maybe Ranking -> Maybe Int -> Either Text (Endpoint () MostActives)
mostActives by count = do
  limit <- top 100 count
  pure $ get ["v1beta1","screener","stocks","most-actives"]
    (optional "by" (metric <$> by) ++ limit)
  where
    metric ByVolume = "volume"
    metric ByTrades = "trades"

-- | Request 1–50 gainers and as many losers. The default is ten per side.
movers :: MarketType -> Maybe Int -> Either Text (Endpoint () Movers)
movers market count = get ["v1beta1","screener",kind,"movers"] <$> top 50 count
  where
    kind = case market of
      Stocks -> "stocks"
      Crypto -> "crypto"

-- | Cumulative stock activity for the trading day.
data MostActive = MostActive
  { activeSymbol :: Text
  , activeVolume :: Int64
  , activeTradeCount :: Int64
  } deriving (Eq, Show)
instance FromJSON MostActive where
  parseJSON = withObject "MostActive" $ \o ->
    MostActive <$> o .: "symbol" <*> o .: "volume" <*> o .: "trade_count"

-- | Ranked stocks and the time the result was computed.
data MostActives = MostActives
  { activeStocks :: [MostActive]
  , activesUpdated :: UTCTime
  } deriving (Eq, Show)
instance FromJSON MostActives where
  parseJSON = withObject "MostActives" $ \o ->
    MostActives <$> o .: "most_actives" <*> timestampAt "last_updated" o

-- | Current price and signed absolute and percentage changes for one symbol.
data Mover = Mover
  { moverSymbol :: Text
  , moverPrice :: Scientific
  , moverChange :: Scientific
  , moverPercentChange :: Scientific
  } deriving (Eq, Show)
instance FromJSON Mover where
  parseJSON = withObject "Mover" $ \o ->
    Mover <$> o .: "symbol" <*> o .: "price" <*> o .: "change" <*> o .: "percent_change"

-- | Separate rankings with the reported market and computation time.
data Movers = Movers
  { gainers :: [Mover]
  , losers :: [Mover]
  , moversMarket :: MarketType
  , moversUpdated :: UTCTime
  } deriving (Eq, Show)
instance FromJSON Movers where
  parseJSON = withObject "Movers" $ \o ->
    Movers <$> o .: "gainers" <*> o .: "losers" <*> o .: "market_type"
           <*> timestampAt "last_updated" o
