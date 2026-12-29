{-# LANGUAGE OverloadedStrings #-}

module BasicSpec (spec) where

import Control.Monad (forM_)
import Data.Aeson (FromJSON, eitherDecodeStrict')
import Data.ByteString (ByteString)
import qualified Data.ByteString.Char8 as BS
import Data.Either (isLeft, isRight)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time (UTCTime (..), fromGregorian)
import Test.Hspec

import Alpaca.Endpoint
import Alpaca.MarketData.Common
import Alpaca.MarketData.Crypto
import Alpaca.MarketData.News
import Alpaca.MarketData.Options
import Alpaca.MarketData.Screener
import Alpaca.Models (ApiError (..), PageToken (..))

-- Independent wire literals. No encoding instances or external fixtures.
stamp :: UTCTime
stamp = UTCTime (fromGregorian 2032 1 1) 0.123456789

time, bar, trade, quote, book, fill, offer, greeks, article :: ByteString
time = "\"2032-01-01T01:00:00.123456789+01:00\""
bar = "{\"t\":" <> time <> ",\"o\":1,\"h\":4,\"l\":0,\"c\":3.000000000000000001,"
   <> "\"v\":0,\"n\":0,\"vw\":0,\"future\":42}"
trade = "{\"t\":" <> time <> ",\"i\":9223372036854775807,\"tks\":\"-\",\"p\":1.25,\"s\":0.000000000000000001}"
quote = "{\"t\":" <> time <> ",\"bp\":1.25,\"bs\":0.012,\"ap\":1.26,\"as\":0.003}"
book = "{\"t\":" <> time <> ",\"b\":[{\"p\":2,\"s\":0.01},{\"p\":1,\"s\":0.02}],\"a\":[]}"
fill = "{\"t\":" <> time <> ",\"x\":\"j\",\"p\":1.999999999999999999,\"s\":4294967295,\"c\":\"a\"}"
offer = "{\"t\":" <> time <> ",\"bx\":\" \",\"bp\":0,\"bs\":0,\"ax\":\"j\",\"ap\":3,\"as\":4294967295,\"c\":\"X\"}"
greeks = "{\"delta\":-0.1234567890123456789,\"gamma\":0.02,\"theta\":-0.03,\"vega\":0.04,\"rho\":-0.05}"
article = "{\"id\":9223372036854775807,\"headline\":\"Kite sails\",\"author\":\"\",\"created_at\":" <> time
       <> ",\"updated_at\":" <> time <> ",\"summary\":\"\",\"content\":\"\",\"images\":[],"
       <> "\"symbols\":[],\"source\":\"Lab\",\"url\":null,\"extra\":false}"

-- Match whole segment lists, unescaped pairs, method, body and status.
-- Every operation also sees an empty result, a bad envelope and HTTP errors.
route :: (Eq a, Show a, FromJSON a) => Either Text (Endpoint () a) -> [Text] -> [(Text,Text)]
      -> ByteString -> a -> ByteString -> [ByteString] -> Expectation
route built path params bytes expected empty bad = do
  built `shouldBe` Right (Endpoint GET path params NoBody (JsonResponse 200))
  endpoint <- either (fail . show) pure built
  let decode = decodeHttpResponse endpoint
  decode 200 bytes `shouldBe` Right expected
  decode 200 empty `shouldSatisfy` isRight
  forM_ ["null","[]","{"] $ \invalid -> decode 200 invalid `shouldSatisfy` isLeft
  forM_ bad $ \invalid -> decode 200 invalid `shouldSatisfy` isLeft
  forM_ [400,401,403,429,500] $ \status ->
    decode status "{\"code\":7,\"message\":\"test\"}"
      `shouldBe` Left (UnexpectedStatus status (Just (ApiError (Just 7) "test")))
  decode 204 bytes `shouldBe` Left (UnexpectedStatus 204 Nothing)

-- Replace a known fragment to make one independent change per case.
replace :: ByteString -> ByteString -> ByteString -> ByteString
replace needle value input
  | BS.null suffix = error ("missing fixture fragment " ++ show needle)
  | otherwise = prefix <> value <> BS.drop (BS.length needle) suffix
  where (prefix,suffix) = BS.breakSubstring needle input

malformed :: (Show a, FromJSON a) => a -> [ByteString] -> Expectation
malformed sample invalid = forM_ invalid $ \bytes ->
  (eitherDecodeStrict' bytes `asTypeOf` Right sample) `shouldSatisfy` isLeft

spec :: Spec
spec = do
  let pairs = ["LO/USD","HI/USD"]
      symbols = [("symbols","LO/USD,HI/USD")]
      q = defaultHistory pairs
      b = CryptoBar stamp 1 4 0 3.000000000000000001 0 0 0
      t = CryptoTrade stamp maxBound 1.25 0.000000000000000001 UnknownSide
      price = CryptoQuote stamp 1.25 0.012 1.26 0.003
      ob = Orderbook stamp [BookLevel 2 0.01,BookLevel 1 0.02] []
      cursor = Just (PageToken "go+/=")
      one = Map.singleton "LO/USD"
      response key row = "{\"" <> key <> "\":{\"LO/USD\":" <> row <> "},\"future\":true}"
      empty key = "{\"" <> key <> "\":{}}"
      emptyPage key = "{\"" <> key <> "\":{},\"next_page_token\":null}"
      page key row = "{\"" <> key <> "\":{\"LO/USD\":[" <> row <> "]},\"next_page_token\":\"go+/=\"}"
      crypto suffix = ["v1beta3","crypto","us"] ++ suffix
      snap = "{\"latestTrade\":" <> trade <> ",\"latestQuote\":" <> quote
          <> ",\"minuteBar\":" <> bar <> ",\"dailyBar\":" <> bar <> ",\"prevDailyBar\":" <> bar <> "}"
      history row = CryptoPage (one [row]) cursor
  describe "Crypto v1beta3" $ do
    it "CryptoBars" $
      route (cryptoBarsWith Us q Day) (crypto ["bars"]) (symbols ++ [("timeframe","1Day")])
        (page "bars" bar) (history b) (emptyPage "bars")
        [empty "bars",page "bars" (replace ",\"vw\":0" "" bar),page "bars" (replace ",\"n\":0" "" bar)]
    it "CryptoTrades" $
      route (cryptoTradesWith Us q) (crypto ["trades"]) symbols
        (page "trades" trade) (history t) (emptyPage "trades")
        [empty "trades",page "trades" (replace "\"-\"" "\"?\"" trade),response "trades" trade]
    it "CryptoQuotes" $
      route (cryptoQuotesWith Us q) (crypto ["quotes"]) symbols
        (page "quotes" quote) (history price) (emptyPage "quotes")
        [empty "quotes",page "quotes" (replace ",\"as\":0.003" "" quote)]
    it "CryptoLatestBars" $
      route (cryptoLatestBars Us pairs) (crypto ["latest","bars"]) symbols
        (response "bars" bar) (CryptoLatest (one b)) (empty "bars") ["{}",page "bars" bar]
    it "CryptoLatestTrades" $
      route (cryptoLatestTrades Us pairs) (crypto ["latest","trades"]) symbols
        (response "trades" trade) (CryptoLatest (one t)) (empty "trades")
        ["{}",response "trades" (replace ",\"tks\":\"-\"" "" trade)]
    it "CryptoLatestQuotes" $
      route (cryptoLatestQuotes Us pairs) (crypto ["latest","quotes"]) symbols
        (response "quotes" quote) (CryptoLatest (one price)) (empty "quotes")
        ["{}",response "quotes" "null",response "quotes" trade]
    it "CryptoLatestOrderbooks" $
      route (cryptoLatestOrderbooks Us pairs) (crypto ["latest","orderbooks"]) symbols
        (response "orderbooks" book) (CryptoLatest (one ob)) (empty "orderbooks")
        ["{}",response "orderbooks" (replace ",\"a\":[]" "" book)
        ,response "orderbooks" (replace "\"b\"" "\"other\"" book)
        ,response "orderbooks" (replace ",\"s\":0.02" "" book)]
    it "CryptoSnapshots" $
      route (cryptoSnapshots Us pairs) (crypto ["snapshots"]) symbols
        (response "snapshots" snap)
        (CryptoLatest (one (CryptoSnapshot (Just t) (Just price) (Just b) (Just b) (Just b))))
        (empty "snapshots") ["{}",response "snapshots" "{\"minuteBar\":null}",response "snapshots" "[]"]
    it "preserves fractional volume, buyer and seller trades and sparse snapshots" $ do
      eitherDecodeStrict' (replace "\"v\":0" "\"v\":0.1234567890123456789" bar)
        `shouldBe` Right b { cryptoBarVolume = 0.1234567890123456789 }
      forM_ [("\"B\"",Buyer),("\"S\"",Seller)] $ \(raw,side) ->
        eitherDecodeStrict' (replace "\"-\"" raw trade) `shouldBe` Right t { cryptoTradeSide = side }
      eitherDecodeStrict' "{\"future\":true}" `shouldBe` Right (CryptoSnapshot Nothing Nothing Nothing Nothing Nothing)
    it "checks nanosecond spelling, calendar validity and int64 ranges" $ do
      malformed b [replace time ("\"" <> invalid <> "\"") bar
        | invalid <- ["2032-01-01T00:00Z","2032-01-01T00:00:00.0000000001Z","2032-01-01 00:00:00Z",
                      "2032-01-01T00:00:00+01","2032-02-31T00:00:00Z","2032-01-01T23:59:60Z"]]
      malformed t [replace "9223372036854775807" "9223372036854775808" trade,
                   replace "\"i\"" "\"id\"" trade, replace "\"p\":1.25" "\"p\":\"1.25\"" trade]
  optionSpec
  newsSpec
  screenerSpec
  validationSpec

optionSpec :: Spec
optionSpec = describe "Options v1beta1" $ do
  let contracts = ["LO320109P00005000","LO320109C00010000"]
      symbols = [("symbols","LO320109P00005000,LO320109C00010000")]
      q = defaultHistory contracts
      s = defaultSnapshotQuery
      path suffix = ["v1beta1","options"] ++ suffix
      one = Map.singleton "LO320109P00005000"
      response key row = "{\"" <> key <> "\":{\"LO320109P00005000\":" <> row <> "}}"
      empty key = "{\"" <> key <> "\":{},\"next_page_token\":null}"
      withToken row = "{\"snapshots\":{\"LO320109P00005000\":" <> row <> "},\"next_page_token\":\"more\"}"
      page key row = "{\"" <> key <> "\":{\"LO320109P00005000\":[" <> row
        <> "]},\"currency\":\"USD\",\"next_page_token\":null}"
      b = OptionBar stamp 1 4 0 3.000000000000000001 0 0 0
      t = OptionTrade stamp "j" 1.999999999999999999 maxBound "a"
      ask = OptionQuote stamp " " 0 0 "j" 3 maxBound "X"
      g = Greeks (-0.1234567890123456789) 0.02 (-0.03) 0.04 (-0.05)
      blank = OptionSnapshot Nothing Nothing Nothing Nothing Nothing Nothing Nothing
      full = OptionSnapshot (Just t) (Just ask) (Just b) (Just b) (Just b) (Just g) (Just 0.19)
      snapshot = "{\"latestTrade\":" <> fill <> ",\"latestQuote\":" <> offer <> ",\"minuteBar\":" <> bar
        <> ",\"dailyBar\":" <> bar <> ",\"prevDailyBar\":" <> bar <> ",\"greeks\":" <> greeks
        <> ",\"impliedVolatility\":0.19,\"future\":true}"
      more = Just (PageToken "more")
  it "optionBars" $
    route (optionBarsWith q Week) (path ["bars"]) (symbols ++ [("timeframe","1Week")])
      (page "bars" bar) (OptionPage (one [b]) Nothing (Just "USD")) (empty "bars")
      [page "bars" (replace "\"v\":0" "\"v\":0.5" bar),page "bars" (replace ",\"vw\":0" "" bar)
      ,replace "\"USD\"" "null" (page "bars" bar),"{\"bars\":{}}"]
  it "OptionTrades" $
    route (optionTradesWith q) (path ["trades"]) symbols
      (page "trades" fill) (OptionPage (one [t]) Nothing (Just "USD")) (empty "trades")
      [page "trades" (replace "\"a\"" "[]" fill), page "trades" (replace "\"x\"" "\"z\"" fill)
      ,page "trades" (replace "4294967295" "-1" fill),"{\"trades\":{}}"]
  it "OptionLatestQuotes" $
    route (optionLatestQuotes contracts Nothing) (path ["quotes","latest"]) symbols
      (response "quotes" offer) (OptionLatest (one ask)) "{\"quotes\":{}}"
      ["{}",response "quotes" (replace "4294967295" "4294967296" offer)
      ,response "quotes" (replace ",\"c\":\"X\"" "" offer),response "quotes" (replace "\"bx\"" "\"x\"" offer)]
  it "OptionLatestTrades" $
    route (optionLatestTrades contracts Nothing) (path ["trades","latest"]) symbols
      (response "trades" fill) (OptionLatest (one t)) "{\"trades\":{}}"
      ["{}",page "trades" fill,response "trades" (replace "4294967295" "1.5" fill)]
  it "OptionSnapshots" $
    route (optionSnapshots contracts s) (path ["snapshots"]) symbols
      (withToken snapshot) (OptionSnapshots (one full) more) (empty "snapshots")
      ["{\"snapshots\":{}}", withToken "{\"greeks\":null}", withToken "{\"latestTrade\":null}"
      ,withToken (replace ",\"rho\":-0.05" "" snapshot), withToken "{\"impliedVolatility\":\"1\"}"]
  it "OptionChain" $
    route (optionChain "LO" s defaultChainFilters) (path ["snapshots","LO"]) []
      (withToken "{\"future\":42}") (OptionSnapshots (one blank) more) (empty "snapshots")
      ["{}",withToken "null",withToken "{\"prevDailyBar\":{}}","{\"snapshots\":[],\"next_page_token\":null}"]
  it "OptionMetaConditions" $
    route (Right (optionMetaConditions OptionTradeTick)) (path ["meta","conditions","trade"]) []
      "{\"A\":\"Open\",\"a\":\"New\"}" (OptionConditions (Map.fromList [("A","Open"),("a","New")]))
      "{}" ["{\"A\":null}","{\"conditions\":{}}"]
  it "OptionMetaExchanges" $
    route (Right optionMetaExchanges) (path ["meta","exchanges"]) []
      "{\"x\":\"Lab\"}" (OptionExchanges (Map.singleton "x" "Lab")) "{}" ["{\"x\":42}"]
  it "decodes Greeks and volatility independently" $ do
    eitherDecodeStrict' ("{\"greeks\":" <> greeks <> "}") `shouldBe` Right blank { optionGreeks = Just g }
    eitherDecodeStrict' "{\"impliedVolatility\":0}" `shouldBe` Right blank { impliedVolatility = Just 0 }
  it "resumes snapshots and filtered chains through an empty contract page" $ do
    let opts = SnapshotQuery (Just Indicative) (Just (DateOnly (utctDay stamp))) (Just 1) Nothing
        filters = defaultChainFilters { chainType = Just Call, rootSymbol = Just "LO2" }
        expected = [("feed","indicative"),("updated_since","2032-01-01"),("limit","1"),("page_token","more")]
    p <- either fail pure (eitherDecodeStrict' "{\"snapshots\":{},\"next_page_token\":\"more\"}")
    next <- maybe (fail "missing cursor") pure (nextSnapshotPage p opts)
    fmap endpointQuery (optionSnapshots contracts next) `shouldBe` Right (symbols ++ expected)
    fmap endpointQuery (optionChain "LO" next filters)
      `shouldBe` Right (expected ++ [("type","call"),("root_symbol","LO2")])
    nextSnapshotPage (OptionSnapshots Map.empty Nothing) next `shouldBe` Nothing

newsSpec :: Spec
newsSpec = describe "News v1beta1" $ do
  let item = NewsArticle 9223372036854775807 "Kite sails" "" stamp stamp "" (Just "") [] [] "Lab" Nothing
      news row = "{\"news\":[" <> row <> "],\"next_page_token\":null}"
      image size = "{\"size\":\"" <> size <> "\",\"url\":\"https://kite.invalid/x\"}"
  it "News" $
    route (newsArticlesWith (defaultHistory []) (NewsContent Nothing Nothing)) ["v1beta1","news"] []
      (news article) (NewsPage [item] Nothing) "{\"news\":[],\"next_page_token\":null}"
      ["{\"news\":[]}",news (replace ",\"content\":\"\"" "" article),news (replace ",\"images\":[]" "" article)
      ,news (replace "\"content\":\"\"" "\"content\":null" article),news (replace "\"images\":[]" "\"images\":null" article)]
  it "requires all mandatory fields and a real URI when given" $ do
    eitherDecodeStrict' (replace ",\"url\":null" "" article) `shouldBe` Right item
    eitherDecodeStrict' (replace ".123456789+" ".123456789012+" article)
      `shouldBe` Right item { articleCreatedAt = UTCTime (utctDay stamp) 0.123456789012 }
    malformed item [replace ("\"" <> key <> "\"") "\"absent\"" article
      | key <- ["id","headline","author","created_at","updated_at","summary","content","images","symbols","source"]]
    malformed item [replace "9223372036854775807" "9223372036854775808" article,
                    replace "\"Kite sails\"" "\"\"" article, replace "\"Lab\"" "\"\"" article,
                    replace "null" "\"no uri\"" article,replace time "\"2032-02-31T12:00:00Z\"" article]
  it "accepts additional timestamp digits at picosecond resolution and validates the whole field" $ do
    let created = replace time "\"2032-01-01T00:00:00.1234567890120Z\"" article
        both = replace time "\"2032-01-01T01:00:00.0000000000000+01:00\"" created
        expected = item { articleCreatedAt = UTCTime (utctDay stamp) 0.123456789012,
                          articleUpdatedAt = UTCTime (utctDay stamp) 0 }
    eitherDecodeStrict' both `shouldBe` Right expected
    eitherDecodeStrict' (replace "0120Z" "01298765Z" both) `shouldBe` Right expected
    malformed item [replace "0120Z" invalid both | invalid <- ["012.0Z","012xZ","0123+24:00"]]
  it "checks bracketed article and image URI hosts without rewriting them" $ do
    let withHost url = replace "null" ("\"" <> url <> "\"")
          (replace "\"images\":[]" ("\"images\":[{\"size\":\"small\",\"url\":\"" <> url <> "\"}]") article)
    forM_ ["https://[v7.a:b]/p","https://[V1.foo]/","https://[vAB.foo]/","https://[v2a.ab]/p",
           "https://[::ffff:192.0.1.1]/","https://name@[V01.a:!]:80/a?x=3#t",
           "https://[fe80::1]/photo%25?q=a%25#b%25","https://exa%25mple.invalid/"] $ \url -> do
      let text = Text.pack (BS.unpack url)
      eitherDecodeStrict' (withHost url) `shouldBe` Right item
        { articleUrl = Just text, articleImages = [NewsImage "small" text] }
    forM_ ["https://[vG.name]/","https://[v.abc]/","https://[v1.]/","https://[v1.a%20]/",
           "https://[::ffff:192.00.1.1]/","https://x/[V1.name]","https://[v1.name]:bad/",
           "https://[fe80::1%25eth0]/","https://[::1%25en0]/"] $ \url ->
      malformed item [replace "null" ("\"" <> url <> "\"") article,
                      replace "\"images\":[]" ("\"images\":[{\"size\":\"thumb\",\"url\":\"" <> url <> "\"}]") article]
  it "keeps all image sizes, rejects malformed or duplicated images" $ do
    let sizes = ["thumb","small","large"]
        images values = replace "\"images\":[]" ("\"images\":[" <> BS.intercalate "," values <> "]") article
        url = "https://kite.invalid/news"
    eitherDecodeStrict' (replace "null" "\"https://kite.invalid/news\"" (images (map image sizes)))
      `shouldBe` Right item { articleUrl = Just url,
        articleImages = [NewsImage size "https://kite.invalid/x" | size <- ["thumb","small","large"]] }
    malformed item [images [image "small",image "small"],images [image "other"],images ["{}"],
                    images [replace "https://kite.invalid/x" "relative" (image "thumb")]]
  it "keeps all four flag combinations, sort and dates across continuation" $ do
    let flags = [(True,"true"),(False,"false")]
        q = (defaultHistory ["LO","HI"]) { historyStart = Just (DateOnly (utctDay stamp)), historySort = Just Desc }
    forM_ flags $ \(a,x) -> forM_ flags $ \(b,y) -> do
      let build token = nextHistoryPage token q >>= \next ->
            either (const Nothing) (Just . endpointQuery) (newsArticlesWith next (NewsContent (Just a) (Just b)))
      build (Just (PageToken "x+")) `shouldBe` Just
        [("start","2032-01-01"),("symbols","LO,HI"),("sort","desc"),("include_content",x),
         ("exclude_contentless",y),("page_token","x+")]
      build Nothing `shouldBe` Nothing

screenerSpec :: Spec
screenerSpec = describe "Screeners v1beta1" $ do
  let root = ["v1beta1","screener","stocks"]
      active = "{\"most_actives\":[{\"symbol\":\"LO\",\"trade_count\":3,\"volume\":9223372036854775807}],\"last_updated\":" <> time <> "}"
      moversBody = "{\"market_type\":\"stocks\",\"last_updated\":" <> time
        <> ",\"gainers\":[],\"losers\":[{\"symbol\":\"HI\",\"price\":1.000000000000000001,\"change\":-1,\"percent_change\":-50}]}"
      empty = ",\"last_updated\":" <> time <> "}"
  it "MostActives" $
    route (mostActives Nothing Nothing) (root ++ ["most-actives"]) [] active
      (MostActives [MostActive "LO" maxBound 3] stamp) ("{\"most_actives\":[]" <> empty)
      [replace "9223372036854775807" "1.1" active,replace "trade_count" "count" active
      ,replace time "\"bad\"" active,"{\"most_actives\":[]}"]
  it "Movers" $
    route (movers Stocks Nothing) (root ++ ["movers"]) [] moversBody
      (Movers [] [Mover "HI" 1.000000000000000001 (-1) (-50)] Stocks stamp)
      ("{\"market_type\":\"stocks\",\"gainers\":[],\"losers\":[]" <> empty)
      [replace "stocks" "other" moversBody,replace "gainers" "other" moversBody
      ,replace "percent_change" "percent" moversBody,replace "last_updated" "unknown" moversBody]
  it "keeps the reported crypto market and supports ranking by volume" $ do
    fmap endpointQuery (mostActives (Just ByVolume) Nothing) `shouldBe` Right [("by","volume")]
    fmap moversMarket (eitherDecodeStrict' (replace "stocks" "crypto" moversBody)) `shouldBe` Right Crypto

validationSpec :: Spec
validationSpec = describe "Basic limits, selection and pagination" $ do
  let q = defaultHistory ["LO"]
      s = defaultSnapshotQuery
      f = defaultChainFilters
      news h = newsArticlesWith h (NewsContent Nothing Nothing)
      checkLimit cap build = do
        forM_ [1,cap] $ \n -> build (Just n) `shouldSatisfy` isRight
        forM_ [0,cap+1] $ \n -> build (Just n) `shouldSatisfy` isLeft
  it "applies the distinct inclusive limits" $ do
    checkLimit 10000 (\n -> cryptoBarsWith Us q { historyLimit = n } Day)
    checkLimit 10000 (\n -> optionTradesWith q { historyLimit = n })
    checkLimit 1000 (\n -> optionSnapshots ["LO"] s { snapshotLimit = n })
    checkLimit 1000 (\n -> optionChain "LO" s { snapshotLimit = n } f)
    checkLimit 50 (\n -> news q { historyLimit = n })
    checkLimit 100 (mostActives Nothing)
    checkLimit 50 (movers Stocks)
  it "enforces the 100-contract cap on every contract-list operation" $ do
    let requests xs =
          [endpointQuery <$> optionBarsWith (defaultHistory xs) Day
          ,endpointQuery <$> optionTradesWith (defaultHistory xs)
          ,endpointQuery <$> optionLatestQuotes xs (Just Indicative)
          ,endpointQuery <$> optionLatestTrades xs (Just Indicative)
          ,endpointQuery <$> optionSnapshots xs s]
        contracts n = ["LO" <> Text.pack (show i) | i <- [1..n :: Int]]
    requests (contracts 100) `shouldSatisfy` all isRight
    forM_ [[],[""],["LO,HI"],["A B"],["A\0"],contracts 101] $ \bad ->
      requests bad `shouldSatisfy` all isLeft
    cryptoLatestBars Us (contracts 101) `shouldSatisfy` isRight
    news (defaultHistory (contracts 101)) `shouldSatisfy` isRight
  it "checks required pairs, symbols, and single path segments" $ do
    forM_ ["","A,B"," A","B\n","B\0"] $ \bad -> do
      cryptoLatestQuotes Us [bad] `shouldSatisfy` isLeft
      news (defaultHistory [bad]) `shouldSatisfy` isLeft
      optionChain bad s f `shouldSatisfy` isLeft
      optionChain "LO" s f { rootSymbol = Just bad } `shouldSatisfy` isLeft
    forM_ [".",".."] $ \bad -> optionChain bad s f `shouldSatisfy` isLeft
    cryptoSnapshots Us [] `shouldSatisfy` isLeft
    cryptoQuotesWith Us (defaultHistory []) `shouldSatisfy` isLeft
  it "uses all locations on history and latest data and keeps OPRA explicit" $ do
    forM_ [(Us,"us"),(Us1,"us-1"),(Us2,"us-2"),(Eu1,"eu-1"),(Bs1,"bs-1")] $ \(loc,name) -> do
      let root = ["v1beta3","crypto",name]
      fmap endpointPath (cryptoTradesWith loc q) `shouldBe` Right (root ++ ["trades"])
      fmap endpointPath (cryptoLatestQuotes loc ["LO/USD"]) `shouldBe` Right (root ++ ["latest","quotes"])
    fmap endpointQuery (optionLatestQuotes ["LO"] (Just Opra)) `shouldBe` Right [("symbols","LO"),("feed","opra")]
    fmap endpointQuery (optionChain "LO" s { snapshotFeed = Just Opra } f) `shouldBe` Right [("feed","opra")]
  it "validates bounds, timeframes and inclusive chain filters" $ do
    let a = utctDay stamp
        b = fromGregorian 2032 1 2
        badDay = fromGregorian 10000 1 1
        exact = f { expirationDate = Just a, expirationDateGte = Just a, expirationDateLte = Just a,
                    strikePriceGte = Just 8, strikePriceLte = Just 8 }
    optionChain "LO" s exact `shouldSatisfy` isRight
    forM_ [exact { expirationDate = Just b },exact { expirationDateGte = Just b },
           exact { strikePriceLte = Just 7.999999999999999999 },f { expirationDate = Just badDay }] $
      \invalid -> optionChain "LO" s invalid `shouldSatisfy` isLeft
    optionSnapshots ["LO"] s { snapshotUpdatedSince = Just (DateOnly badDay) } `shouldSatisfy` isLeft
    forM_ [q { historyStart = Just (AtUTC stamp), historyEnd = Just (DateOnly a) },
           q { historyStart = Just (DateOnly badDay) },q { historyEnd = Just (AtUTC (UTCTime a (-1))) },
           q { historyPageToken = Just (PageToken "") }] $ \invalid -> do
      optionTradesWith invalid `shouldSatisfy` isLeft
      cryptoQuotesWith Us invalid `shouldSatisfy` isLeft
      news invalid `shouldSatisfy` isLeft
    forM_ [Minutes 0,Minutes 60,Hours 0,Hours 24,Months 5,Months 13] $ \invalid -> do
      cryptoBarsWith Us q invalid `shouldSatisfy` isLeft
      optionBarsWith q invalid `shouldSatisfy` isLeft
  it "preserves opaque tokens on empty pages and rejects invalid cursors" $ do
    let h = q { historyLimit = Just 7, historySort = Just Desc, historyStart = Just (AtUTC stamp) }
        token = Just (PageToken "go+/=%")
        build = cryptoBarsWith Us h (Minutes 1)
    first <- either (fail . show) pure build
    page <- either (fail . show) pure (decodeHttpResponse first 200 "{\"bars\":{},\"next_page_token\":\"go+/=%\"}")
    nextHistoryPage (cryptoPageToken page) h `shouldBe` Just h { historyPageToken = token }
    nextHistoryPage Nothing h `shouldBe` Nothing
    forM_ ["\"\"","7","[]"] $ \bad -> do
      let suffix = ",\"next_page_token\":" <> bad <> "}"
      malformed page ["{\"bars\":{}" <> suffix]
      malformed (OptionPage Map.empty Nothing Nothing :: OptionPage OptionTrade) ["{\"trades\":{}" <> suffix]
      malformed (OptionSnapshots Map.empty Nothing) ["{\"snapshots\":{}" <> suffix]
      malformed (NewsPage [] Nothing) ["{\"news\":[]" <> suffix]
    optionChain "LO" s { snapshotPageToken = Just (PageToken "") } f `shouldSatisfy` isLeft
