{-# LANGUAGE OverloadedStrings #-}

module EventContractsSpec (spec) where

import Control.Monad (forM_)
import Data.Aeson (FromJSON, eitherDecodeStrict')
import Data.Either (isLeft, isRight)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Text.Encoding (encodeUtf8)
import Data.Time (UTCTime (..), fromGregorian)
import Test.Hspec

import Alpaca.Decimal (Decimal, parseDecimal)
import Alpaca.Endpoint
import Alpaca.MarketData.Common
import Alpaca.MarketData.EventContracts
import Alpaca.Models (PageToken (..))

stamp :: UTCTime
stamp = UTCTime (fromGregorian 2036 2 29) 0.123456789

decimal :: Text -> Decimal
decimal = either (error . show) id . parseDecimal

-- Hand-authored wires. The repeated symbol is intentionally case-sensitive.
instant, bar, trade, quote, contract, summary :: Text
instant = "\"2036-02-29T01:00:00.123456789+01:00\""
bar = "{\"t\":" <> instant <> ",\"o\":\"0.2\",\"h\":\"1.000\",\"l\":\"0\",\"c\":\"0.91\","
   <> "\"v\":\"10.25\",\"n\":9223372036854775807,\"vw\":\"0.50123000000000000001\"}"
trade = "{\"t\":" <> instant <> ",\"x\":\"kalshi\",\"p\":\"0.30\",\"s\":\"4.005\",\"tks\":\"no\"}"
quote = "{\"t\":" <> instant <> ",\"x\":\"kalshi\",\"ybp\":\"0.24\",\"ybs\":\"1.02\","
     <> "\"yap\":\"0.28\",\"yas\":\"3.06\",\"nbp\":\"0.72\",\"nbs\":\"3.06\","
     <> "\"nap\":\"0.76\",\"nas\":\"1.02\"}"
summary = "\"exchange\":\"kalshi\",\"symbol\":\"kA\",\"title\":\"Kite range\",\"updated_at\":" <> instant
contract = "{" <> summary <> ",\"event_symbol\":\"WIND\",\"contract_type\":\"scalar\","
  <> "\"status\":\"settled\",\"categories\":[],\"tags\":[\"Air Speed\"],\"can_close_early\":true,"
  <> "\"currency\":\"USD\",\"subtitle\":\"km\",\"exchange_status\":\"done\","
  <> "\"open_ts\":\"2036-02-20T02:00:00Z\",\"close_ts\":" <> instant
  <> ",\"expected_resolution_ts\":" <> instant <> ",\"latest_resolution_ts\":" <> instant
  <> ",\"settlement_ts\":" <> instant <> ",\"settlement_value\":\"0.6250\","
  <> "\"result\":\"5\",\"rules_primary\":\"flight\",\"rules_secondary\":\"calm\"}"

route :: (Show a, Eq a, FromJSON a) => Either Text (Endpoint () a) -> [Text]
      -> [(Text,Text)] -> Text -> a -> Text -> Expectation
route built suffix params body expected empty = do
  built `shouldBe` Right (Endpoint GET (["v1","event_contracts"] ++ suffix) params NoBody (JsonResponse 200))
  endpoint <- either (fail . show) pure built
  let decode status = decodeHttpResponse endpoint status . encodeUtf8
  decode 200 body `shouldBe` Right expected
  decode 200 empty `shouldSatisfy` isRight
  forM_ ["[]","{\"wrong\":1}","null","{"] $ \bad -> decode 200 bad `shouldSatisfy` isLeft
  forM_ [204,400,403,429,500] $ \status -> decode status body `shouldSatisfy` isLeft

reject :: (Show a, FromJSON a) => a -> Text -> [(Text,Text)] -> Expectation
reject sample original changes = forM_ changes $ \(needle,replacement) -> do
  let changed = Text.replace needle replacement original
  changed `shouldNotBe` original
  (eitherDecodeStrict' (encodeUtf8 changed) `asTypeOf` Right sample) `shouldSatisfy` isLeft

spec :: Spec
spec = do
  let symbols = ["kA","Ka"]
      selection = [("symbols","kA,Ka"),("exchange","kalshi")]
      q = eventHistory Kalshi symbols stamp
      params = selection ++ [("start","2036-02-29T00:00:00.123456789Z")]
      token = Just (PageToken "y+/=%")
      one = Map.singleton "kA"
      b = EventBar stamp (decimal "0.2") (decimal "1.000") (decimal "0") (decimal "0.91")
          (decimal "10.25") maxBound (decimal "0.50123000000000000001")
      t = EventTrade stamp Kalshi (decimal "0.30") (decimal "4.005") No
      p = EventQuote stamp Kalshi (decimal "0.24") (decimal "1.02") (decimal "0.28") (decimal "3.06")
          (decimal "0.72") (decimal "3.06") (decimal "0.76") (decimal "1.02")
      page k row = "{\"" <> k <> "\":{\"kA\":[" <> row <> "]},\"next_page_token\":\"y+/=%\"}"
      emptyPage k = "{\"" <> k <> "\":{},\"next_page_token\":null}"
      latest k row = "{\"" <> k <> "\":{\"kA\":" <> row <> "}}"
      empty k = "{\"" <> k <> "\":{}}"
      snap = "{\"latestTrade\":" <> trade <> ",\"latestQuote\":" <> quote <> ",\"minuteBar\":"
          <> bar <> ",\"dailyBar\":" <> bar <> ",\"prevDailyBar\":" <> bar <> "}"
      snapshot = EventSnapshot (Just t) (Just p) (Just b) (Just b) (Just b)
  describe "Event contract pricing" $ do
    it "EventContractBars" $
      route (eventContractBars q Week) ["bars"] (params ++ [("timeframe","1Week")])
        (page "bars" bar) (EventPage (one [b]) token) (emptyPage "bars")
    it "EventContractTrades" $
      route (eventContractTrades q) ["trades"] params (page "trades" trade)
        (EventPage (one [t]) token) (emptyPage "trades")
    it "EventContractQuotes" $
      route (eventContractQuotes q) ["quotes"] params (page "quotes" quote)
        (EventPage (one [p]) token) (emptyPage "quotes")
    it "EventContractLatestBars" $
      route (eventContractLatestBars Kalshi symbols) ["latest","bars"] selection
        (latest "bars" bar) (EventLatest (one b)) (empty "bars")
    it "EventContractLatestTrades" $
      route (eventContractLatestTrades Kalshi symbols) ["latest","trades"] selection
        (latest "trades" trade) (EventLatest (one t)) (empty "trades")
    it "EventContractLatestQuotes" $
      route (eventContractLatestQuotes Kalshi symbols) ["latest","quotes"] selection
        (latest "quotes" quote) (EventLatest (one p)) (empty "quotes")
    it "EventContractSnapshots" $ do
      route (eventContractSnapshots Kalshi symbols) ["snapshots"] selection
        (latest "snapshots" snap) (EventLatest (one snapshot)) (latest "snapshots" "{}")
      reject snapshot snap [("\"latestTrade\":" <> trade,"\"latestTrade\":null"),("\"vw\"","\"v2\"")]
    it "retains zeros, YES trades and sparse snapshots" $ do
      let zeroed = foldr (\n -> Text.replace n "0") quote ["0.24","1.02","0.76"]
      eitherDecodeStrict' (encodeUtf8 zeroed) `shouldBe` Right p
        { yesBidPrice = decimal "0", yesBidSize = decimal "0"
        , noAskPrice = decimal "0", noAskSize = decimal "0" }
      let yes = Text.replace "\"no\"" "\"yes\"" trade
      eitherDecodeStrict' (encodeUtf8 ("{\"latestTrade\":" <> yes <> "}"))
        `shouldBe` Right (EventSnapshot (Just t { eventTakerSide = Yes }) Nothing Nothing Nothing Nothing)
    it "rejects invalid numbers, missing sides, bad enums and imprecise timestamps" $ do
      reject b bar [("\"0.2\"","0.2"),("0.91","9e-1"),("1.000","1.001"),
                    ("9223372036854775807","9223372036854775808"),("123456789","1234567890")]
      reject t trade [("no","buy"),("kalshi","other"),("\"4.005\"","null"),
                      ("2036-02-29","2035-02-29"),("01:00:00","01:00")]
      reject p quote [(field,"absent") | field <- ["ybp","ybs","yap","yas","nbp","nbs","nap","nas","x"]]
    it "preserves a full query across an empty page and rejects bad cursors" $ do
      let full = q { pricingEnd = Just stamp, pricingSort = Just Desc, pricingLimit = Just 1 }
      e <- either (fail . show) pure (eventContractBars full Day)
      let decode = decodeHttpResponse e 200
      fmap (\v -> nextEventPage v full) (decode "{\"bars\":{},\"next_page_token\":\"y+/=%\"}")
        `shouldBe` Right (Just full { pricingPageToken = token })
      fmap (\v -> nextEventPage v full) (decode (encodeUtf8 (emptyPage "bars"))) `shouldBe` Right Nothing
      forM_ ["{\"bars\":{}}","{\"bars\":{},\"next_page_token\":\"\"}"] $ \x ->
        decode x `shouldSatisfy` isLeft
    it "checks required symbols, aggregation intervals, timestamp order and limits" $ do
      eventContractLatestBars Kalshi (replicate 1000 "K") `shouldSatisfy` isRight
      forM_ [[],[""],["a,b"],["w t"],["x\0"],replicate 1001 "x"] $ \xs -> do
        eventContractLatestTrades Kalshi xs `shouldSatisfy` isLeft
        eventContractQuotes q { pricingSymbols = xs } `shouldSatisfy` isLeft
      eventContractBars q (Months 5) `shouldSatisfy` isLeft
      forM_ [q { pricingStart = UTCTime (fromGregorian 10000 1 1) 0 },
             q { pricingEnd = Just (UTCTime (utctDay stamp) 0) },
             q { pricingLimit = Just 0 },q { pricingLimit = Just 10001 },
             q { pricingPageToken = Just (PageToken "") }] $ \v ->
        eventContractTrades v `shouldSatisfy` isLeft

  let c = Contract Kalshi "kA" "WIND" Scalar Settled "Kite range" [] ["Air Speed"] True "USD" stamp
            (Just "km") (Just "done") (Just (UTCTime (fromGregorian 2036 2 20) 7200))
            (Just stamp) (Just stamp) (Just stamp) (Just stamp) (Just (decimal "0.6250"))
            (Just "5") (Just "flight") (Just "calm")
      ser = "{" <> summary <> ",\"categories\":[\"Sky\"],\"tags\":[],\"subtitle\":\"Lab\","
        <> "\"description\":\"test\",\"series_type\":\"daily\",\"recurrence_label\":\"day\",\"volume\":\"1.90\"}"
      s = Series Kalshi "kA" "Kite range" ["Sky"] [] stamp (Just "Lab") (Just "test")
            (Just "daily") (Just "day") (Just (decimal "1.90"))
      event = Event Kalshi "kA" "Kite range" stamp Nothing Nothing Nothing
      nested = "{" <> summary <> ",\"series_symbol\":\"S\",\"subtitle\":\"Race\",\"contracts\":[" <> contract <> "]}"
      catalog k rows = "{\"" <> k <> "\":[" <> rows <> "],\"next_page_token\":\"y+/=%\"}"
      terminal k = "{\"" <> k <> "\":[],\"next_page_token\":null}"
  describe "Event contract discovery" $ do
    it "ListEventContractCategories" $
      route (Right (listEventContractCategories [])) ["categories"] []
        "{\"Field games\":[\"A\",\"a b\"],\"Sky\":[]}"
        (Categories (Map.fromList [("Field games",["A","a b"]),("Sky",[])])) "{}"
    it "ListEventContractContracts" $ do
      route (listEventContractContracts defaultContracts) ["contracts"] [] (catalog "contracts" contract)
        (CatalogPage [c] token) (terminal "contracts")
      reject c contract [("scalar","future"),("settled","other"),("\"0.6250\"","0.625"),
        ("\"currency\"","\"ccy\""),("\"settlement_ts\":" <> instant,"\"settlement_ts\":null"),
        ("02:00:00Z","02:00Z"),("\"can_close_early\":true","\"can_close_early\":1")]
    it "ListEventContractEvents" $ do
      let rows = nested <> ",{" <> summary <> "},{" <> summary <> ",\"contracts\":[]}"
      route (listEventContractEvents defaultEvents) ["events"] [] (catalog "events" rows)
        (CatalogPage [event { eventSeriesSymbol = Just "S", eventSubtitle = Just "Race", eventContracts = Just [c] },
                      event,event { eventContracts = Just [] }] token) (terminal "events")
      reject event nested [(contract,"{}"),(contract,"null"),("\"contracts\":[" <> contract <> "]","\"contracts\":null")]
    it "ListEventContractSeries" $ do
      route (listEventContractSeries defaultSeries) ["series"] []
        (catalog "series" ser) (CatalogPage [s] token) (terminal "series")
      reject s ser [("\"1.90\"","1.90"),("tags","other"),("updated_at","time")]
    it "preserves discovery filters on empty pages and requires the nullable cursor" $ do
      let full = CatalogQuery [Kalshi] ["S"] ["Sky"] (SeriesFilters ["a b","Ab"]) (Just 1) Nothing
      e <- either (fail . show) pure (listEventContractSeries full)
      let decode = decodeHttpResponse e 200
      fmap (\v -> nextCatalogPage v full) (decode (encodeUtf8 (catalog "series" "")))
        `shouldBe` Right (Just full { catalogToken = token })
      forM_ ["{\"series\":[]}","{\"series\":[],\"next_page_token\":\"\"}"] $ \x ->
        decode x `shouldSatisfy` isLeft
    it "rejects invalid filters, dates and catalog limits" $ do
      forM_ [defaultSeries { catalogLimit = Just 5001 },defaultSeries { catalogLimit = Just 0 },
             defaultSeries { catalogToken = Just (PageToken "") },
             defaultSeries { catalogCategories = [""] },
             defaultSeries { catalogFilters = SeriesFilters ["a,b"] }] $ \v ->
        listEventContractSeries v `shouldSatisfy` isLeft
      listEventContractEvents defaultEvents { catalogFilters = EventFilters ["a,b"] Nothing Nothing }
        `shouldSatisfy` isLeft
      listEventContractContracts defaultContracts { catalogFilters =
        ContractFilters [] [] [] (Just (UTCTime (utctDay stamp) 90000)) } `shouldSatisfy` isLeft
