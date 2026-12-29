{-# LANGUAGE OverloadedStrings #-}

module StockSpec (spec) where

import Control.Monad (forM_)
import Data.Aeson (FromJSON, eitherDecodeStrict')
import Data.ByteString (ByteString)
import Data.Either (isLeft)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time (UTCTime (..), fromGregorian)

import Alpaca.Endpoint
import Alpaca.MarketData.Common
import Alpaca.MarketData.Stocks
import Alpaca.Models (PageToken (..))
import Test.Hspec

-- Independent wire bytes and expected values. These numbers would lose
-- information through a Double or a signed 64-bit trade ID.
bar, trade, quote, auctions :: ByteString
bar = "{\"t\":\"2019-03-04T00:00:00.123456789Z\",\"o\":4,\"h\":5,\"l\":3,"
   <> "\"c\":4.000000000000000001,\"v\":321,\"n\":12,\"vw\":4.035,\"extra\":false}"
trade = "{\"t\":\"2019-03-04T01:00:00.123456789+01:00\",\"i\":18446744073709551615,"
     <> "\"x\":\"V\",\"p\":3.999999999999999999,\"s\":4294967295,\"c\":[\"@\",\"?\"],"
     <> "\"z\":\"N\",\"f\":\" \",\"u\":\"corrected\",\"future\":{}}"
quote = "{\"t\":\"2019-03-04T00:00:00.123456789Z\",\"bx\":\"Q\",\"bp\":3.9,\"bs\":7,"
     <> "\"ax\":\" \",\"ap\":0,\"as\":0,\"c\":[\"B\",\"A\"],\"z\":\"O\"}"
auctions = "{\"d\":\"2019-03-04\",\"o\":[{\"t\":\"2019-03-04T00:00:00.123456789Z\","
        <> "\"x\":\"V\",\"p\":4.000000000000000001,\"c\":\"O\"}],"
        <> "\"c\":[{\"t\":\"2019-03-04T01:00:00Z\",\"x\":\"H\",\"p\":5,\"s\":8,\"c\":\"C\"}]}"

stamp :: UTCTime
stamp = UTCTime (fromGregorian 2019 3 4) 0.123456789

expectedBar :: StockBar
expectedBar = StockBar stamp 4 5 3 4.000000000000000001 321 12 4.035

expectedTrade :: StockTrade
expectedTrade = StockTrade stamp maxBound "V" 3.999999999999999999 maxBound
  ["@","?"] "N" (Just ' ') (Just Corrected)

expectedQuote :: StockQuote
expectedQuote = StockQuote stamp "Q" 3.9 7 " " 0 0 ["B","A"] "O"

expectedAuctions :: DailyAuctions
expectedAuctions = DailyAuctions (utctDay stamp)
  [Auction stamp "V" 4.000000000000000001 "O" Nothing]
  [Auction (UTCTime (utctDay stamp) 3600) "H" 5 "C" (Just 8)]

emptySnapshot :: StockSnapshot
emptySnapshot = StockSnapshot Nothing Nothing Nothing Nothing Nothing Nothing Nothing

-- Omit every optional input. The safety-only suite independently checks
-- the fully populated, URL-encoded requests against the same operation IDs.
route :: (Eq a, Show a, FromJSON a) => Either Text (Endpoint () a) -> [Text]
      -> [(Text, Text)] -> ByteString -> a -> [ByteString] -> Expectation
route built suffix params bytes expected invalid = do
  built `shouldBe` Right (Endpoint GET (["v2","stocks"] ++ suffix) params NoBody (JsonResponse 200))
  endpoint <- either (fail . show) pure built
  decodeHttpResponse endpoint 200 bytes `shouldBe` Right expected
  decodeHttpResponse endpoint 403 bytes `shouldBe` Left (UnexpectedStatus 403 Nothing)
  forM_ ("null" : "[]" : invalid) $ \bad ->
    decodeHttpResponse endpoint 200 bad `shouldSatisfy` isLeft

spec :: Spec
spec = do
  describe "US stocks v2 minimal requests and typed responses" $ do
    let h = defaultStockHistory
        l = defaultLatestOptions
        syms = ["KITE","WIND"]
        symbols = [("symbols","KITE,WIND")]
        usd = Just "USD"
        next = Just (PageToken "go+/=")
        many field value = "{\"" <> field <> "\":{\"KITE\":" <> value <> "},\"currency\":\"USD\"}"
        one field value = "{\"symbol\":\"KITE\",\"" <> field <> "\":" <> value <> ",\"currency\":\"USD\"}"
        page field row = "{\"" <> field <> "\":{\"KITE\":[" <> row
          <> "]},\"currency\":\"USD\",\"next_page_token\":\"go+/=\",\"other\":1}"
        single field row = "{\"symbol\":\"KITE\",\"" <> field <> "\":[" <> row
          <> "],\"next_page_token\":null,\"currency\":\"USD\"}"
        multiPage row = StockPage (Map.singleton "KITE" [row]) next usd
        onePage row = SingleStockPage "KITE" [row] Nothing usd
        multiLatest row = LatestStocks (Map.singleton "KITE" row) usd
        oneLatest row = LatestStock "KITE" row usd
    it "StockAuctions" $
      route (stockAuctions syms h) ["auctions"] symbols
        (page "auctions" auctions) (multiPage expectedAuctions)
        [single "auctions" auctions, page "auctions" "{\"d\":\"2019-03-04\",\"o\":[]}"]
    it "StockAuctionSingle" $
      route (stockAuctionSingle "KITE" h) ["KITE","auctions"] []
        (single "auctions" auctions) (onePage expectedAuctions)
        [page "auctions" auctions, single "auctions" "{\"d\":\"2019-02-29\",\"o\":[],\"c\":[]}"]
    it "StockBars" $
      route (stockBarsWith syms h Day []) ["bars"] (symbols ++ [("timeframe","1Day")])
        (page "bars" bar) (multiPage expectedBar)
        [single "bars" bar, many "bars" "[]", page "bars" "null"]
    it "StockBarSingle" $
      route (stockBarSingle "KITE" h Week []) ["KITE","bars"] [("timeframe","1Week")]
        (single "bars" bar) (onePage expectedBar)
        [page "bars" bar, "{\"bars\":[],\"next_page_token\":null}"]
    it "StockTrades" $
      route (stockTradesWith syms h) ["trades"] symbols
        (page "trades" trade) (multiPage expectedTrade)
        [single "trades" trade, page "trades" "{}"]
    it "StockTradeSingle" $
      route (stockTradeSingle "KITE" h) ["KITE","trades"] []
        (single "trades" trade) (onePage expectedTrade)
        [page "trades" trade, one "trades" "[]"]
    it "StockQuotes" $
      route (stockQuotesWith syms h) ["quotes"] symbols
        (page "quotes" quote) (multiPage expectedQuote)
        [single "quotes" quote, page "quotes" "{}"]
    it "StockQuoteSingle" $
      route (stockQuoteSingle "KITE" h) ["KITE","quotes"] []
        (single "quotes" quote) (onePage expectedQuote)
        [page "quotes" quote, single "quotes" "null"]
    it "StockLatestBars" $
      route (stockLatestBars syms l) ["bars","latest"] symbols
        (many "bars" bar) (multiLatest expectedBar) [one "bar" bar, page "bars" bar]
    it "StockLatestBarSingle" $
      route (stockLatestBarSingle "KITE" l) ["KITE","bars","latest"] []
        (one "bar" bar) (oneLatest expectedBar) [many "bars" bar, one "bar" "null"]
    it "StockLatestTrades" $
      route (stockLatestTrades syms l) ["trades","latest"] symbols
        (many "trades" trade) (multiLatest expectedTrade) [one "trade" trade, page "trades" trade]
    it "StockLatestTradeSingle" $
      route (stockLatestTradeSingle "KITE" l) ["KITE","trades","latest"] []
        (one "trade" trade) (oneLatest expectedTrade) [many "trades" trade, one "trade" "{}"]
    it "StockLatestQuotes" $
      route (stockLatestQuotes syms l) ["quotes","latest"] symbols
        (many "quotes" quote) (multiLatest expectedQuote) [one "quote" quote, page "quotes" quote]
    it "StockLatestQuoteSingle" $
      route (stockLatestQuoteSingle "KITE" l) ["KITE","quotes","latest"] []
        (one "quote" quote) (oneLatest expectedQuote) [many "quotes" quote, one "quote" "{}"]
    it "StockSnapshots" $
      route (stockSnapshots syms l) ["snapshots"] symbols
        ("{\"KITE\":{\"latestQuote\":" <> quote <> ",\"extra\":42},\"WIND\":{}}")
        (StockSnapshots (Map.fromList [("KITE",emptySnapshot { snapshotLatestQuote = Just expectedQuote })
                                      ,("WIND",emptySnapshot)]))
        ["{\"KITE\":null}", "{\"KITE\":{\"dailyBar\":[]}}", "{\"symbol\":\"KITE\"}"]
    it "StockSnapshotSingle" $
      route (stockSnapshotSingle "KITE" l) ["KITE","snapshot"] []
        ("{\"symbol\":\"KITE\",\"currency\":\"USD\",\"latestTrade\":" <> trade
          <> ",\"latestQuote\":" <> quote <> ",\"minuteBar\":" <> bar
          <> ",\"dailyBar\":" <> bar <> ",\"prevDailyBar\":" <> bar <> "}")
        (StockSnapshot (Just "KITE") usd (Just expectedTrade) (Just expectedQuote)
          (Just expectedBar) (Just expectedBar) (Just expectedBar))
        ["{\"latestTrade\":{}}","{\"currency\":false}","{\"prevDailyBar\":null}"]
    it "StockMetaConditions" $
      route (Right (stockMetaConditions QuoteTick TapeC)) ["meta","conditions","quote"] [("tape","C")]
        "{\"?\":\"Synthetic flag\"}" (StockConditions (Map.singleton "?" "Synthetic flag"))
        ["{\"?\":null}"]
    it "StockMetaExchanges" $
      route (Right (stockMetaExchanges Nothing)) ["meta","exchanges"] []
        "{\" \":\"No venue\"}" (StockExchanges (Map.singleton " " "No venue")) ["{\"B\":1}"]
  filters
  responses

filters :: Spec
filters = describe "stock filters" $ do
  let h = defaultStockHistory
      l = defaultLatestOptions
      params = fmap endpointQuery
      frames = [(Minutes 1,"1Min"), (Minutes 59,"59Min"), (Hours 1,"1Hour"), (Hours 23,"23Hour")
               ,(Day,"1Day"), (Week,"1Week"), (Months 1,"1Month"), (Months 2,"2Month")
               ,(Months 3,"3Month"), (Months 4,"4Month"), (Months 6,"6Month"), (Months 12,"12Month")]
  it "covers every interval and rejects adjacent and skipped values" $ do
    forM_ frames $ \(frame,value) ->
      params (stockBarSingle "KITE" h frame []) `shouldBe` Right [("timeframe",value)]
    forM_ ([Minutes 0,Minutes 60,Hours 0,Hours 24] ++ map Months [0,5,7,8,9,10,11,13]) $ \frame -> do
      stockBarSingle "KITE" h frame [] `shouldSatisfy` isLeft
      stockBarsWith ["KITE"] h frame [] `shouldSatisfy` isLeft
  it "groups adjustments under a single key" $ do
    forM_ [([Raw],"raw"), ([All],"all"), ([Split,Dividend,SpinOff],"split,dividend,spin-off")] $
      \(modes,value) -> params (stockBarSingle "KITE" h Day modes) `shouldBe`
        Right [("timeframe","1Day"),("adjustment",value)]
  it "checks both ends of the page limit and includes equal bounds" $ do
    forM_ [(1,"1"),(10000,"10000")] $ \(n,value) -> do
      let q = h { stockStart = Just (AtTime stamp), stockEnd = Just (AtTime stamp), stockLimit = Just n }
      params (stockTradeSingle "KITE" q) `shouldBe` Right
        [("start","2019-03-04T00:00:00.123456789Z"),("end","2019-03-04T00:00:00.123456789Z"),("limit",value)]
    forM_ [h { stockLimit = Just 0 }, h { stockLimit = Just 10001 }, h { stockPageToken = Just (PageToken "") }
          ,h { stockStart = Just (OnDate (fromGregorian 2019 3 5)), stockEnd = Just (AtTime stamp) }
          ,h { stockStart = Just (AtTime stamp), stockEnd = Just (AtTime (stamp { utctDayTime = 0 })) }
          ,h { stockEnd = Just (OnDate (fromGregorian 10000 1 1)) }
          ,h { stockAsOf = Just (AsOf (fromGregorian (-1) 1 1)) }] $ \q -> do
      stockAuctions ["KITE"] q `shouldSatisfy` isLeft
      stockQuoteSingle "KITE" q `shouldSatisfy` isLeft
  it "only renders leap seconds at a UTC month boundary" $ do
    let end day = h { stockEnd = Just (AtTime (UTCTime day 86400.1)) }
    stockTradeSingle "KITE" (end (fromGregorian 2025 4 3)) `shouldSatisfy` isLeft
    params (stockTradeSingle "KITE" (end (fromGregorian 2016 12 31))) `shouldBe`
      Right [("end","2016-12-31T23:59:60.1Z")]
  it "rejects invalid symbols and currencies without imposing an options symbol cap" $ do
    stockLatestTrades [] l `shouldSatisfy` isLeft
    stockAuctions [] h `shouldSatisfy` isLeft
    forM_ [""," KIT","KI TE","KITE,WIND","K\0T"] $ \bad -> do
      stockSnapshots ["KITE",bad] l `shouldSatisfy` isLeft
      stockQuoteSingle bad h `shouldSatisfy` isLeft
    forM_ [".",".."] $ \bad -> stockLatestBarSingle bad l `shouldSatisfy` isLeft
    forM_ ["","US","USD ","usd","US2","ABÉ"] $ \bad -> do
      stockQuoteSingle "KITE" h { stockCurrency = Just bad } `shouldSatisfy` isLeft
      stockSnapshots ["KITE"] l { latestCurrency = Just bad } `shouldSatisfy` isLeft
    let symbols = map (("KIT" <>) . Text.pack . show) [1..101 :: Int]
    params (stockTradesWith symbols h) `shouldBe` Right [("symbols",Text.intercalate "," symbols)]
  it "uses a dated mapping for a rename and disables mapping explicitly" $ do
    let q = h { stockStart = Just (OnDate (fromGregorian 2019 3 1)), stockEnd = Just (AtTime stamp)
              , stockAsOf = Just (AsOf (fromGregorian 2019 3 7)), stockSort = Just Asc
              , stockCurrency = Just "EUR", stockFeed = Just Iex }
    -- OLD became KITE on March 6. Mapped older records use the new key.
    route (stockTradesWith ["KITE"] q) ["trades"]
      [("symbols","KITE"),("start","2019-03-01"),("end","2019-03-04T00:00:00.123456789Z")
      ,("sort","asc"),("asof","2019-03-07"),("feed","iex"),("currency","EUR")]
      ("{\"trades\":{\"KITE\":[" <> trade <> "]},\"currency\":\"EUR\",\"next_page_token\":null}")
      (StockPage (Map.singleton "KITE"
        [expectedTrade]) Nothing (Just "EUR")) []
    params (stockTradeSingle "OLD" h { stockAsOf = Just NoMapping }) `shouldBe` Right [("asof","-")]
  it "uses only SIP for auctions and keeps historical and latest feed choices distinct" $ do
    let feeds = [(Iex,"iex"),(Sip,"sip"),(Boats,"boats"),(Bruce,"bruce"),(Otc,"otc")]
    forM_ feeds $ \(feed,value) -> do
      let old = h { stockFeed = Just feed, stockEnd = Just (OnDate (utctDay stamp)) }
      params (stockBarSingle "KITE" old Day []) `shouldBe`
        Right [("end","2019-03-04"),("timeframe","1Day"),("feed",value)]
      if feed == Sip then params (stockAuctionSingle "KITE" old) `shouldBe`
        Right [("end","2019-03-04"),("feed","sip")]
      else do
        stockAuctionSingle "KITE" old `shouldSatisfy` isLeft
        stockAuctions ["KITE"] old `shouldSatisfy` isLeft
    let latestFeeds = [(Latest f,v) | (f,v) <- feeds] ++ [(Overnight,"overnight"),(DelayedSip,"delayed_sip")]
    forM_ latestFeeds $ \(feed,value) -> do
      params (stockLatestTradeSingle "KITE" (LatestOptions (Just feed) Nothing)) `shouldBe` Right [("feed",value)]
      endpointQuery (stockMetaExchanges (Just feed)) `shouldBe` [("feed",value)]
  it "selects both tick types on each of the three condition tapes" $
    forM_ [(TradeTick,"trade"),(QuoteTick,"quote")] $ \(tick,name) ->
      forM_ [(TapeA,"A"),(TapeB,"B"),(TapeC,"C")] $ \(tape,code) -> do
        let endpoint = stockMetaConditions tick tape
        endpointPath endpoint `shouldBe` ["v2","stocks","meta","conditions",name]
        endpointQuery endpoint `shouldBe` [("tape",code)]
        decodeResponse endpoint "{\"@\":\"Sample\"}" `shouldBe`
          Right (StockConditions (Map.singleton "@" "Sample"))

responses :: Spec
responses = describe "stock response edge cases" $ do
  it "preserves all filters on empty and partial pages, stopping on null" $ do
    let h = StockHistory (Just (OnDate (utctDay stamp))) (Just (AtTime stamp))
              (Just 1) (Just Asc) Nothing (Just NoMapping) (Just Iex) (Just "CAD")
        next = Just (PageToken "+xyz/=")
        resumed = h { stockPageToken = next }
    many <- either (fail . show) pure $ stockQuotesWith ["KITE","WIND"] h
    let empty = decodeResponse many "{\"quotes\":{},\"next_page_token\":\"+xyz/=\"}"
    empty `shouldBe` Right (StockPage Map.empty next Nothing)
    fmap (\p -> nextStockPage (pageToken p) h) empty `shouldBe` Right (Just resumed)
    one <- either (fail . show) pure $ stockQuoteSingle "KITE" resumed
    let final = decodeResponse one "{\"quotes\":[],\"symbol\":\"KITE\",\"next_page_token\":null}"
    final `shouldBe` Right (SingleStockPage "KITE" [] Nothing Nothing)
    fmap (\p -> nextStockPage (singlePageToken p) resumed) final `shouldBe` Right Nothing
    forM_ ["\"\"","7","[]"] $ \bad -> do
      decodeResponse many ("{\"quotes\":{},\"next_page_token\":" <> bad <> "}") `shouldSatisfy` isLeft
      decodeResponse one ("{\"symbol\":\"KITE\",\"quotes\":[],\"next_page_token\":" <> bad <> "}") `shouldSatisfy` isLeft
    decodeResponse many "{\"quotes\":{}}" `shouldSatisfy` isLeft
    decodeResponse one "{\"symbol\":\"KITE\",\"quotes\":[]}" `shouldSatisfy` isLeft
  it "accepts empty results and partial snapshots with unrecognized fields" $ do
    eitherDecodeStrict' "{\"bars\":{}}" `shouldBe` Right (LatestStocks Map.empty Nothing :: LatestStocks StockBar)
    eitherDecodeStrict' "{}" `shouldBe` Right (StockSnapshots Map.empty)
    eitherDecodeStrict' "{}" `shouldBe` Right emptySnapshot
    eitherDecodeStrict' "{\"futureFlag\":true}" `shouldBe` Right emptySnapshot
    eitherDecodeStrict' "{\"future\":{\"k\":2}}" `shouldBe` Right emptySnapshot
    eitherDecodeStrict' "{\"flag\":true,\"future\":{\"currency\":\"CAD\"}}" `shouldBe` Right emptySnapshot
    eitherDecodeStrict' ("{\"KITE\":{\"future\":7},\"WIND\":{\"minuteBar\":" <> bar <> "}}") `shouldBe`
      Right (StockSnapshots (Map.fromList [("KITE",emptySnapshot)
                                        ,("WIND",emptySnapshot { snapshotMinuteBar = Just expectedBar })]))
    eitherDecodeStrict' ("{\"minuteBar\":" <> bar <> ",\"future\":[]}") `shouldBe`
      Right emptySnapshot { snapshotMinuteBar = Just expectedBar }
    eitherDecodeStrict' "{\"d\":\"2019-03-04\",\"o\":[],\"c\":[]}" `shouldBe`
      Right (DailyAuctions (utctDay stamp) [] [])
  it "rejects a flat observation in place of a symbol map" $ do
    let flat = "{\"minuteBar\":" <> bar <> "}"
        bySymbol = "{\"KITE\":" <> flat <> "}"
    (eitherDecodeStrict' flat :: Either String StockSnapshots) `shouldSatisfy` isLeft
    eitherDecodeStrict' bySymbol `shouldBe` Right
      (StockSnapshots (Map.singleton "KITE" emptySnapshot { snapshotMinuteBar = Just expectedBar }))
  it "ignores nested snapshot extensions regardless of their shape" $ do
    forM_ ["{\"future\":{\"currency\":\"CAD\"}}"
          ,"{\"stats\":{\"dailyBar\":{\"adjusted\":false}}}"
          ,"{\"metadata\":{\"symbol\":\"metadata\"}}"
          ,"{\"stats\":{\"dailyBar\":" <> bar <> "}}"
          ,"{\"valuation\":{\"currency\":{\"code\":\"CAD\"},\"value\":10}}"] $ \extra -> do
      eitherDecodeStrict' extra `shouldBe` Right emptySnapshot
      eitherDecodeStrict' ("{\"KITE\":" <> extra <> ",\"WIND\":{\"minuteBar\":" <> bar <> "}}") `shouldBe`
        Right (StockSnapshots (Map.fromList [("KITE",emptySnapshot)
                                           ,("WIND",emptySnapshot { snapshotMinuteBar = Just expectedBar })]))
    -- Only the single-symbol response declares symbol and currency.
    eitherDecodeStrict' "{\"KITE\":{\"symbol\":5,\"currency\":false}}" `shouldBe`
      Right (StockSnapshots (Map.singleton "KITE" emptySnapshot))
    (eitherDecodeStrict' "{\"symbol\":5}" :: Either String StockSnapshot) `shouldSatisfy` isLeft
  it "requires seconds and an RFC 3339 timezone in stock timestamps" $
    forM_ ["00:01Z","00:01:07","00:01:07+06","00:01:07+0230","00:01:07.9999999991Z"] $ \time ->
      (eitherDecodeStrict' ("{\"t\":\"2019-03-04T" <> time <> "\",\"x\":\"Q\",\"c\":\"A\",\"p\":1}")
        :: Either String Auction) `shouldSatisfy` isLeft
  it "requires four unsigned year digits in auction dates" $
    forM_ ["02024-02-29","10000-01-01","+2024-01-01","-2024-02-29"] $ \day ->
      (eitherDecodeStrict' ("{\"d\":\"" <> day <> "\",\"o\":[],\"c\":[]}")
        :: Either String DailyAuctions) `shouldSatisfy` isLeft
  it "checks leap seconds after conversion to UTC instead of rolling them into the next minute" $ do
    let decodeTime raw = auctionTime <$> eitherDecodeStrict'
          ("{\"t\":\"" <> raw <> "\",\"x\":\"Q\",\"c\":\"A\",\"p\":1}")
        leap = UTCTime (fromGregorian 2016 12 31) 86400.999999999
    forM_ ["2016-12-31T23:59:60.999999999Z","2016-12-31T15:59:60.999999999-08:00"
          ,"2017-01-01T04:59:60.999999999+05:00"] $ \raw ->
      decodeTime raw `shouldBe` Right leap
    forM_ ["2024-02-29T12:45:60Z","2024-02-29T23:59:60+03:00","2025-04-03T23:59:60Z"] $ \raw ->
      decodeTime raw `shouldSatisfy` isLeft
  it "keeps feed-specific exchange maps separate" $ do
    decodeResponse (stockMetaExchanges (Just (Latest Sip))) "{\"B\":\"Venue one\"}" `shouldBe`
      Right (StockExchanges (Map.singleton "B" "Venue one"))
    decodeResponse (stockMetaExchanges (Just (Latest Boats))) "{\"B\":\"Venue two\"}" `shouldBe`
      Right (StockExchanges (Map.singleton "B" "Venue two"))
  it "distinguishes unmodified, invalidated, corrected and future prints" $ do
    let prefix = "{\"t\":\"2019-03-04T00:00:00.123456789Z\",\"i\":42,\"x\":\"H\","
              <> "\"p\":3,\"s\":12,\"c\":[],\"z\":\"A\""
        row = StockTrade stamp 42 "H" 3 12 [] "A" Nothing Nothing
    eitherDecodeStrict' (prefix <> "}") `shouldBe` Right row
    forM_ [("canceled",Canceled),("incorrect",Incorrect),("corrected",Corrected),("new",UnknownUpdate "new")] $
      \(code,update) -> eitherDecodeStrict' (prefix <> ",\"u\":\"" <> code <> "\",\"f\":\"Q\"}") `shouldBe`
        Right row { stockTradeFacility = Just 'Q', stockTradeUpdate = Just update }
    forM_ ["\"f\":\"\"","\"f\":\"QQ\"","\"u\":true","\"u\":null"] $ \bad ->
      (eitherDecodeStrict' (prefix <> "," <> bad <> "}") :: Either String StockTrade) `shouldSatisfy` isLeft
  it "rejects missing stock fields, wrong code shapes and invalid or overflowing quantities" $ do
    let prefix = "{\"t\":\"2019-03-04T00:00:00Z\",\"x\":\"H\",\"p\":3,\"z\":\"B\","
        invalidTrades = ["\"i\":0,\"s\":1","\"s\":1,\"c\":[]","\"i\":1,\"s\":1,\"c\":\"T\""
                        ,"\"i\":1,\"s\":1.1,\"c\":[]","\"i\":1,\"s\":-1,\"c\":[]"
                        ,"\"i\":1,\"s\":4294967296,\"c\":[]","\"i\":18446744073709551616,\"s\":1,\"c\":[]"]
    forM_ invalidTrades $ \bad ->
      (eitherDecodeStrict' (prefix <> bad <> "}") :: Either String StockTrade) `shouldSatisfy` isLeft
    forM_ ["\"c\":[1]","\"c\":\"R\"","\"c\":null"] $ \bad ->
      (eitherDecodeStrict' (prefix <> "\"bx\":\"Q\",\"bp\":1,\"bs\":1,\"ax\":\"V\",\"ap\":1,\"as\":1,"
        <> bad <> "}") :: Either String StockQuote) `shouldSatisfy` isLeft
    forM_ ["\"n\":2","\"vw\":1","\"n\":1.3,\"vw\":1","\"n\":1,\"vw\":null"] $ \bad ->
      (eitherDecodeStrict' ("{\"t\":\"2019-03-04T00:00:00Z\",\"o\":1,\"c\":1,\"h\":1,\"l\":1,\"v\":1,"
        <> bad <> "}") :: Either String StockBar) `shouldSatisfy` isLeft
    forM_ ["{\"t\":\"noon\",\"x\":\"Q\",\"c\":\"A\",\"p\":1}"
          ,"{\"t\":\"2019-03-04T00:00:00Z\",\"x\":\"Q\",\"c\":[\"A\"],\"p\":1}"
          ,"{\"t\":\"2019-03-04T00:00:00Z\",\"x\":\"Q\",\"c\":\"A\",\"p\":1,\"s\":1.5}"] $ \bad ->
      (eitherDecodeStrict' bad :: Either String Auction) `shouldSatisfy` isLeft
