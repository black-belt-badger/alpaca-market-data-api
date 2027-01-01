{-# LANGUAGE OverloadedStrings #-}

-- | Stock activity and stock or crypto movers. Results are ordered lists,
-- without pagination. A ranking does not grant access to its source feed.
--
-- An RFC 3339 offset can move a decoded instant outside UTC years
-- 0000–9999. Successful response decoding need not make a timestamp
-- a valid request bound. Check the result of the request builder.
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
data Ranking
  = ByVolume -- ^ Rank by traded volume.
  | ByTrades -- ^ Rank by number of trades.
  deriving (Eq, Show)

-- | Which daily price changes to rank.
-- An unfamiliar market type fails response decoding.
data MarketType
  = Stocks -- ^ Select the stock market.
  | Crypto -- ^ Select the crypto market.
  deriving (Eq, Show)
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
-- An explicit count outside 1–100, including zero, returns 'Left'.
mostActives :: Maybe Ranking -> Maybe Int -> Either Text (Endpoint () MostActives)
mostActives by count = do
  limit <- top 100 count
  pure $ get ["v1beta1","screener","stocks","most-actives"]
    (optional "by" (metric <$> by) ++ limit)
  where
    metric ByVolume = "volume"
    metric ByTrades = "trades"

-- | Request 1–50 gainers and as many losers. The default is ten per side.
-- Changes compare the latest close with the previous close. Stock
-- rankings are split-adjusted and reset at market open. Until then
-- they show the previous market day. Crypto resets at midnight.
-- The provider reference does not specify the midnight time zone.
movers :: MarketType -> Maybe Int -> Either Text (Endpoint () Movers)
movers market count = get ["v1beta1","screener",kind,"movers"] <$> top 50 count
  where
    kind = case market of
      Stocks -> "stocks"
      Crypto -> "crypto"

-- | Cumulative stock activity for the trading day.
data MostActive
  = -- | Activity totals for one symbol.
    MostActive
      { activeSymbol :: Text -- ^ Provider symbol identifying the instrument.
      , activeVolume :: Int64 -- ^ Traded volume as reported for the instrument.
      , activeTradeCount :: Int64 -- ^ Number of reported trades.
      }
  deriving (Eq, Show)
instance FromJSON MostActive where
  parseJSON = withObject "MostActive" $ \o ->
    MostActive <$> o .: "symbol" <*> o .: "volume" <*> o .: "trade_count"

-- | Ranked stocks and the time the result was computed.
data MostActives
  = -- | Ranked US stocks with the last update instant.
    MostActives
      { activeStocks :: [MostActive] -- ^ Stock activity in ranking order.
      , activesUpdated :: UTCTime -- ^ UTC time of the ranking update. RFC 3339, at most nine fractional digits.
      }
  deriving (Eq, Show)
instance FromJSON MostActives where
  parseJSON = withObject "MostActives" $ \o ->
    MostActives <$> o .: "most_actives" <*> timestampAt "last_updated" o

-- | Reported price and signed changes in price units and percent for one symbol.
data Mover
  = -- | Price and change for a ranked symbol.
    Mover
      { moverSymbol :: Text -- ^ Provider symbol identifying the instrument.
      , moverPrice :: Scientific -- ^ Reported price for this instrument.
      , moverChange :: Scientific -- ^ Signed change in price units from the previous close.
      , moverPercentChange :: Scientific -- ^ Relative change in percent.
      }
  deriving (Eq, Show)
instance FromJSON Mover where
  parseJSON = withObject "Mover" $ \o ->
    Mover <$> o .: "symbol" <*> o .: "price" <*> o .: "change" <*> o .: "percent_change"

-- | Separate rankings with the reported market and computation time.
-- Compare 'moversMarket' with the requested market before routing the
-- result. Either recognized response market decodes regardless of the request.
data Movers
  = -- | Leaders on each side of the selected market.
    Movers
      { gainers :: [Mover] -- ^ Symbols ranked on the gaining side.
      , losers :: [Mover] -- ^ Symbols ranked on the losing side.
      , moversMarket :: MarketType -- ^ Market used for the ranking.
      , moversUpdated :: UTCTime -- ^ UTC time of the ranking update. RFC 3339, at most nine fractional digits.
      }
  deriving (Eq, Show)
instance FromJSON Movers where
  parseJSON = withObject "Movers" $ \o ->
    Movers <$> o .: "gainers" <*> o .: "losers" <*> o .: "market_type"
           <*> timestampAt "last_updated" o
