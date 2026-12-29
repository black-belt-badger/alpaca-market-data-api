{-# LANGUAGE OverloadedStrings #-}

module MarketDataSpec (spec) where

import Data.Aeson (FromJSON, eitherDecode)
import qualified Data.ByteString.Lazy as LBS
import qualified Data.Map.Strict as Map
import Data.Maybe (listToMaybe)
import Data.Scientific (Scientific)
import Data.Text (Text)
import Data.Time (UTCTime (..), fromGregorian)
import Alpaca.Endpoint
import Alpaca.MarketData.Common
import Alpaca.MarketData.Crypto
import Alpaca.MarketData.News
import Alpaca.MarketData.Options
import Alpaca.MarketData.Stocks
import Alpaca.Models (PageToken (..))
import Test.Hspec

query :: [Text] -> MarketQuery
query symbols = MarketQuery symbols Nothing Nothing Nothing Nothing Nothing

utc :: UTCTime
utc = UTCTime (fromGregorian 2024 1 3) 0

load :: FromJSON a => FilePath -> IO (Either String a)
load name = eitherDecode <$> LBS.readFile ("test/fixtures/market-data/" ++ name ++ ".json")

shouldDecode :: (FromJSON a, Show a) => FilePath -> (a -> Expectation) -> Expectation
shouldDecode name assertion = do
  result <- load name
  case result of
    Left err -> expectationFailure err
    Right value -> assertion value

spec :: Spec
spec = do
  describe "stocks" $ do
    it "builds bar, trade and quote endpoints with stock-only extras" $ do
      let q = (query ["AAPL","TSLA"]) { marketLimit = Just 100, marketSort = Just Desc }
      case stockBars q (Minutes 5) [Split] (Just Iex) of
        Left err -> expectationFailure (show err)
        Right endpoint -> do
          endpointMethod endpoint `shouldBe` GET
          endpointPath endpoint `shouldBe` ["v2","stocks","bars"]
          endpointQuery endpoint `shouldBe`
            [("symbols","AAPL,TSLA"),("limit","100"),("sort","desc"),
             ("timeframe","5Min"),("adjustment","split"),("feed","iex")]
          endpointResponse endpoint `shouldBe` JsonResponse 200
      fmap endpointPath (stockTrades q Nothing) `shouldBe` Right ["v2","stocks","trades"]
      fmap endpointPath (stockQuotes q Nothing) `shouldBe` Right ["v2","stocks","quotes"]
      fmap endpointQuery (stockTrades q (Just Otc)) `shouldBe`
        Right [("symbols","AAPL,TSLA"),("limit","100"),("sort","desc"),("feed","otc")]
    it "serializes multiple adjustments as one query key" $ do
      let q = query ["AAPL"]
      fmap endpointQuery (stockBars q Day [Split, SpinOff] (Just Sip))
        `shouldBe` Right
          [("symbols","AAPL"),("timeframe","1Day"),
           ("adjustment","split,spin-off"),("feed","sip")]
    it "decodes stock bars and preserves pagination filters" $
      shouldDecode "stock-bars" $ \(BarsPage page) -> do
        Map.keys (symbolPageData page) `shouldBe` ["ZKLT"]
        fmap barClose (firstFor "ZKLT" page) `shouldBe` Just 32.16
        (barTradeCount =<< firstFor "ZKLT" page) `shouldBe` Just 97
        (barVwap =<< firstFor "ZKLT" page) `shouldBe` Just 31.986417
        symbolPageToken page `shouldBe` Just (PageToken "leaf+17/a=")
        let nextQuery = nextMarketPage page (query ["ZKLT","YQTR"])
        fmap marketSymbols nextQuery `shouldBe` Just ["ZKLT","YQTR"]
        (marketPageToken =<< nextQuery) `shouldBe` symbolPageToken page
    it "decodes numeric quotes with nanosecond timestamps" $
      shouldDecode "stock-quotes" $ \(QuotesPage page) -> do
        fmap quoteBidPrice (firstFor "ZKLT" page) `shouldBe` Just (31.68 :: Scientific)
        fmap (show . quoteTime) (firstFor "ZKLT" page)
          `shouldBe` Just "2032-04-06 14:12:24.017246839 UTC"
        fmap quoteAskSize (firstFor "ZKLT" page) `shouldBe` Just 0
        (quoteAskExchange =<< firstFor "ZKLT" page) `shouldBe` Just " "
        (quoteConditions =<< firstFor "ZKLT" page) `shouldBe` Just (ConditionList ["R"])
        nextMarketPage page (query ["ZKLT"]) `shouldBe` Nothing
    it "decodes stock trades and conditions" $
      shouldDecode "stock-trades" $ \(TradesPage page) -> do
        (tradeId =<< firstFor "ZKLT" page) `shouldBe` Just 72000047
        (tradeConditions =<< firstFor "ZKLT" page) `shouldBe` Just (ConditionList ["I","@"])
  describe "crypto" $ do
    it "uses current location-specific API paths" $ do
      let q = query ["BTC/USD","ETH/USD"]
      fmap endpointPath (cryptoBars Us1 q Day) `shouldBe`
        Right ["v1beta3","crypto","us-1","bars"]
      fmap endpointPath (cryptoTrades Eu1 q) `shouldBe`
        Right ["v1beta3","crypto","eu-1","trades"]
      fmap endpointPath (cryptoQuotes Us2 q) `shouldBe`
        Right ["v1beta3","crypto","us-2","quotes"]
      fmap endpointQuery (cryptoBars Us q (Hours 1)) `shouldBe`
        Right [("symbols","BTC/USD,ETH/USD"),("timeframe","1Hour")]
    it "decodes bars with fractional crypto volume" $
      shouldDecode "crypto-bars" $ \(BarsPage page) -> do
        fmap barVolume (firstFor "KIP/USD" page) `shouldBe` Just (0.026451 :: Scientific)
        (barTradeCount =<< firstFor "KIP/USD" page) `shouldBe` Just 13
    it "decodes multi-symbol trades with taker side" $
      shouldDecode "crypto-trades" $ \(TradesPage page) -> do
        Map.size (symbolPageData page) `shouldBe` 2
        (tradeTakerSide =<< firstFor "KIP/USD" page)
          `shouldBe` Just "S"
        (tradeTakerSide =<< firstFor "VEL/USD" page) `shouldBe` Just "B"
    it "decodes quotes where exchange/conditions are absent" $
      shouldDecode "crypto-quotes" $ \(QuotesPage page) -> do
        (quoteAskExchange =<< firstFor "KIP/USD" page) `shouldBe` Nothing
        (quoteConditions =<< firstFor "KIP/USD" page) `shouldBe` Nothing
        fmap quoteBidSize (firstFor "KIP/USD" page) `shouldBe` Just (0.6825 :: Scientific)
  describe "options" $ do
    it "builds option bars/trades and enforces contract-symbol limit" $ do
      let q = query ["ZKLT320416P00030000"]
      fmap endpointPath (optionBars q Week) `shouldBe`
        Right ["v1beta1","options","bars"]
      fmap endpointPath (optionTrades q) `shouldBe`
        Right ["v1beta1","options","trades"]
      optionTrades (query (replicate 101 "ZKLT320416P00030000"))
        `shouldBe` Left "too many symbols"
    it "decodes option bars" $
      shouldDecode "option-bars" $ \(BarsPage page) ->
        (barVwap =<< firstFor "ZKLT320416P00030000" page)
          `shouldBe` Just (0.8386 :: Scientific)
    it "decodes option trades with single-letter conditions" $
      shouldDecode "option-trades" $ \(TradesPage page) ->
        fmap (map tradeConditions) (Map.lookup "ZKLT320416C00035000" (symbolPageData page))
          `shouldBe` Just [Just (ConditionCode "S"), Just (ConditionCode "a")]
  describe "news" $ do
    it "builds news filters and includes pagination without losing fields" $ do
      let request = NewsQuery (Just utc) Nothing ["ZKLT"] (Just Desc)
            (Just 50) (Just True) (Just False) Nothing
      case newsArticles request of
        Left err -> expectationFailure (show err)
        Right endpoint -> do
          endpointPath endpoint `shouldBe` ["v1beta1","news"]
          endpointQuery endpoint `shouldBe`
            [("start","2024-01-03T00:00:00Z"),("symbols","ZKLT"),
             ("sort","desc"),("limit","50"),("include_content","true"),
             ("exclude_contentless","false")]
      shouldDecode "news" $ \page -> do
        let article = listToMaybe (newsItems page)
        fmap articleId article `shouldBe` Just 81000063
        nextNewsToken page `shouldBe` Just (PageToken "desk+73/2=")
        (fmap newsImageSize . listToMaybe =<< fmap articleImages article)
          `shouldBe` Just "thumb"
        let request2 = nextNewsPage page request
        fmap newsSymbols request2 `shouldBe` Just ["ZKLT"]
        (newsLimit =<< request2) `shouldBe` Just 50
        (newsPageToken =<< request2) `shouldBe` nextNewsToken page
    it "rejects out-of-range page sizes" $ do
      let r = NewsQuery Nothing Nothing [] Nothing (Just 51) Nothing Nothing Nothing
      newsArticles r `shouldBe` Left "news limit must be 1..50"
      newsArticles (r { newsLimit = Just 0 }) `shouldBe` Left "news limit must be 1..50"
  describe "validation and pagination" $ do
    it "rejects invalid timeframes and page sizes" $ do
      stockBars (query ["AAPL"]) (Minutes 0) [] Nothing
        `shouldBe` Left "invalid aggregation timeframe"
      stockBars (query ["AAPL"]) (Months 5) [] Nothing
        `shouldBe` Left "invalid aggregation timeframe"
      stockTrades (query ["AAPL"]) Nothing `shouldSatisfy` isRight
      stockQuotes (query ["AAPL"]) Nothing `shouldSatisfy` isRight
      cryptoTrades Us ((query ["BTC/USD"]) { marketLimit = Just 10001 })
        `shouldBe` Left "page size must be 1..10000"
      optionBars (query []) Day `shouldBe` Left "at least one symbol is required"
      stockBars (query [" AAPL"]) Day [] Nothing
        `shouldBe` Left "symbol must be nonempty and cannot contain separators or whitespace"
    it "encodes UTC ranges exactly and continues with the same filters" $ do
      let later = UTCTime (fromGregorian 2024 1 4) 0
          current = (query ["AAPL","TSLA"])
            { marketStart = Just utc, marketEnd = Just later
            , marketLimit = Just 12, marketSort = Just Asc }
          page = SymbolPage Map.empty (Just (PageToken "opaque+token/="))
      case nextMarketPage page current of
        Nothing -> expectationFailure "expected pagination token"
        Just resumed ->
          marketParameters resumed `shouldBe`
            [("symbols","AAPL,TSLA"),("start","2024-01-03T00:00:00Z"),
             ("end","2024-01-04T00:00:00Z"),("limit","12"),
             ("sort","asc"),("page_token","opaque+token/=")]
    it "rejects reversed ranges and empty tokens" $ do
      let later = UTCTime (fromGregorian 2024 1 4) 0
      stockQuotes ((query ["AAPL"]) { marketStart = Just later, marketEnd = Just utc }) Nothing
        `shouldBe` Left "start must not be after end"
      stockQuotes ((query ["AAPL"]) { marketPageToken = Just (PageToken "") }) Nothing
        `shouldBe` Left "page token must not be empty"
    it "still tolerates omitted or null bar statistics on input" $ do
      let fields = "{\"t\":\"2024-01-03T00:00:00Z\",\"o\":1,\"h\":2,\"l\":1,\"c\":2,\"v\":10"
          bar = Bar utc 1 2 1 2 10 Nothing Nothing
      eitherDecode (fields <> "}") `shouldBe` Right bar
      eitherDecode (fields <> ",\"n\":null,\"vw\":null}") `shouldBe` Right bar
    it "rejects malformed page payloads instead of dropping data" $ do
      let bad = "{\"bars\":{\"AAPL\":[{\"t\":\"bad\",\"o\":1,\"h\":2,\"l\":1,\"c\":2,\"v\":10,\"n\":3,\"vw\":1.5}]},\"next_page_token\":null}"
      (eitherDecode bad :: Either String BarsPage) `shouldSatisfy` isLeft
      (eitherDecode "{}" :: Either String BarsPage) `shouldSatisfy` isLeft
      (eitherDecode "{\"bars\":{}}" :: Either String BarsPage) `shouldSatisfy` isLeft
      (eitherDecode "{\"news\":[]}" :: Either String NewsPage) `shouldSatisfy` isLeft
    it "handles API errors separately from successful pages" $ do
      case stockBars (query ["AAPL"]) Day [] Nothing of
        Left err -> expectationFailure (show err)
        Right endpoint -> do
          decodeHttpResponse endpoint 429 "{\"code\":42910000,\"message\":\"too many requests\"}"
            `shouldSatisfy` isLeft
          decodeHttpResponse endpoint 200 "{\"bars\":{},\"next_page_token\":null}"
            `shouldSatisfy` isRight

isRight :: Either a b -> Bool
isRight (Right _) = True
isRight _ = False

isLeft :: Either a b -> Bool
isLeft (Left _) = True
isLeft _ = False

firstFor :: Text -> SymbolPage a -> Maybe a
firstFor symbol page = Map.lookup symbol (symbolPageData page) >>= listToMaybe
