{-# LANGUAGE OverloadedStrings #-}

-- An independent application using the installed REST contracts. All
-- records and responses here are invented, including the news story.
module Basic (basicRoutes, expect) where

import Control.Monad (unless)
import Data.Aeson (FromJSON)
import Data.ByteString (ByteString)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time (UTCTime (..), fromGregorian)

import Alpaca.Endpoint
import Alpaca.MarketData.Common
import Alpaca.MarketData.Crypto
import Alpaca.MarketData.News
import Alpaca.MarketData.Options
import Alpaca.MarketData.Screener
import Alpaca.Models (PageToken (..))

expect :: (FromJSON a, Eq a) => Either Text (Endpoint () a) -> ByteString -> a -> Either Text ()
expect built bytes value = do
  endpoint <- built
  unless (decodeHttpResponse endpoint 200 bytes == Right value) $
    Left ("Unexpected REST response for " <> Text.intercalate "/" (endpointPath endpoint))

basicRoutes :: Either Text ()
basicRoutes = do
  let day = fromGregorian 2032 1 5
      date = Just (DateOnly day)
      at = UTCTime day 0
      history symbols = (defaultHistory symbols) { historyStart = date, historyEnd = date }
      pairs = ["RIG/USD","FLY/USD"]
      pair = Map.singleton "RIG/USD"
      bar = "{\"t\":\"2032-01-05T00:00:00Z\",\"o\":8,\"h\":9,\"l\":8,\"c\":9,\"v\":0.125,\"n\":2,\"vw\":8.5}"
      trade = "{\"t\":\"2032-01-05T00:00:00Z\",\"i\":42,\"tks\":\"B\",\"s\":0.1,\"p\":8}"
      quote = "{\"t\":\"2032-01-05T00:00:00Z\",\"bp\":8,\"bs\":0.5,\"ap\":9,\"as\":0.1}"
      book = "{\"t\":\"2032-01-05T00:00:00Z\",\"b\":[],\"a\":[{\"p\":9,\"s\":0.1}]}"
      b = CryptoBar at 8 9 8 9 0.125 2 8.5
      t = CryptoTrade at 42 8 0.1 Buyer
      q = CryptoQuote at 8 0.5 9 0.1
      page key row = "{\"" <> key <> "\":{\"RIG/USD\":[" <> row <> "]},\"next_page_token\":null}"
      latest key row = "{\"" <> key <> "\":{\"RIG/USD\":" <> row <> "}}"
  expect (cryptoBarsWith Us1 (history pairs) Day) (page "bars" bar) (CryptoPage (pair [b]) Nothing)
  expect (cryptoTradesWith Eu1 (history pairs)) (page "trades" trade) (CryptoPage (pair [t]) Nothing)
  expect (cryptoQuotesWith Us (history pairs)) (page "quotes" quote) (CryptoPage (pair [q]) Nothing)
  expect (cryptoLatestBars Us pairs) (latest "bars" bar) (CryptoLatest (pair b))
  expect (cryptoLatestTrades Us pairs) (latest "trades" trade) (CryptoLatest (pair t))
  expect (cryptoLatestQuotes Us pairs) (latest "quotes" quote) (CryptoLatest (pair q))
  expect (cryptoLatestOrderbooks Us pairs) (latest "orderbooks" book)
    (CryptoLatest (pair (Orderbook at [] [BookLevel 9 0.1])))
  expect (cryptoSnapshots Us pairs) (latest "snapshots" ("{\"latestTrade\":" <> trade <> "}"))
    (CryptoLatest (pair (CryptoSnapshot (Just t) Nothing Nothing Nothing Nothing)))

  let contracts = ["RIG320116C00010000"]
      contract = Map.singleton "RIG320116C00010000"
      feed = Just Indicative
      snapshots = defaultSnapshotQuery { snapshotFeed = feed, snapshotUpdatedSince = date }
      filters = defaultChainFilters { chainType = Just Call, strikePriceLte = Just 12.5 }
      next = Just (PageToken "rig+/=")
  expect (optionBarsWith (history contracts) (Hours 1))
    "{\"bars\":{},\"next_page_token\":\"rig+/=\",\"currency\":\"USD\"}" (OptionPage Map.empty next (Just "USD"))
  expect (optionTradesWith (history contracts))
    "{\"trades\":{\"RIG320116C00010000\":[]},\"next_page_token\":null}" (OptionPage (contract []) Nothing Nothing)
  expect (Right (optionMetaConditions OptionQuoteTick)) "{\"a\":\"Held\"}" (OptionConditions (Map.singleton "a" "Held"))
  expect (Right optionMetaExchanges) "{\"J\":\"Kite\"}" (OptionExchanges (Map.singleton "J" "Kite"))
  expect (optionLatestTrades contracts feed)
    "{\"trades\":{\"RIG320116C00010000\":{\"t\":\"2032-01-05T00:00:00Z\",\"x\":\"J\",\"c\":\"S\",\"p\":1,\"s\":3}}}"
    (OptionLatest (contract (OptionTrade at "J" 1 3 "S")))
  expect (optionLatestQuotes contracts feed)
    "{\"quotes\":{\"RIG320116C00010000\":{\"t\":\"2032-01-05T00:00:00Z\",\"bx\":\"J\",\"bp\":1,\"bs\":2,\"ax\":\"j\",\"ap\":2,\"as\":1,\"c\":\"a\"}}}"
    (OptionLatest (contract (OptionQuote at "J" 1 2 "j" 2 1 "a")))
  expect (optionSnapshots contracts snapshots)
    "{\"snapshots\":{\"RIG320116C00010000\":{\"impliedVolatility\":0.17}},\"next_page_token\":null}"
    (OptionSnapshots (contract (OptionSnapshot Nothing Nothing Nothing Nothing Nothing Nothing (Just 0.17))) Nothing)
  let chain = optionChain "RIG"
  first <- chain snapshots filters
  case decodeHttpResponse first 200 "{\"snapshots\":{},\"next_page_token\":\"rig+/=\"}" of
    Right result | Just resumed <- nextSnapshotPage result snapshots -> do
      second <- chain resumed filters
      unless (endpointQuery second ==
        [("feed","indicative"),("updated_since","2032-01-05"),("page_token","rig+/="),
         ("type","call"),("strike_price_lte","12.5")]) $ Left "Lost chain filters"
      expect (Right second) "{\"snapshots\":{},\"next_page_token\":null}" (OptionSnapshots Map.empty Nothing)
    _ -> Left "Expected a chain continuation"

  expect (newsArticlesWith (history []) (NewsContent (Just True) (Just False)))
    ("{\"news\":[{\"id\":11,\"headline\":\"Rig opens\",\"author\":\"\",\"created_at\":\"2032-01-05T00:00:00Z\","
    <> "\"updated_at\":\"2032-01-05T00:00:00Z\",\"summary\":\"\",\"content\":\"<p>Ready</p>\","
    <> "\"images\":[],\"symbols\":[\"RIG\"],\"source\":\"Kite\",\"url\":null}],\"next_page_token\":null}")
    (NewsPage [NewsArticle 11 "Rig opens" "" at at "" (Just "<p>Ready</p>") [] ["RIG"] "Kite" Nothing] Nothing)
  expect (mostActives (Just ByVolume) (Just 1))
    "{\"most_actives\":[{\"symbol\":\"RIG\",\"volume\":200,\"trade_count\":7}],\"last_updated\":\"2032-01-05T00:00:00Z\"}"
    (MostActives [MostActive "RIG" 200 7] at)
  expect (movers Crypto (Just 1))
    ("{\"market_type\":\"crypto\",\"last_updated\":\"2032-01-05T00:00:00Z\",\"losers\":[],"
    <> "\"gainers\":[{\"symbol\":\"RIG/USD\",\"price\":9,\"change\":1,\"percent_change\":12.5}]}")
    (Movers [Mover "RIG/USD" 9 1 12.5] [] Crypto at)
