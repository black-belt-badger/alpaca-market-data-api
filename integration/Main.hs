{-# LANGUAGE OverloadedStrings #-}

-- | The offline harness checks require no opt-in. Live checks do.
-- No credentials or response bodies are ever written to test output.
module Main (main) where

import Control.Exception (IOException, try)
import Data.Aeson (FromJSON)
import Control.Monad (unless, void)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import qualified Data.ByteString.Lazy as LBS
import Data.ByteString.Builder (toLazyByteString)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Text.Encoding (encodeUtf8)
import Data.Time (UTCTime (..), addUTCTime, fromGregorian, getCurrentTime)
import Network.HTTP.Client
  ( HttpException, Manager
  , Request (method, host, path, queryString, requestHeaders, responseTimeout, redirectCount, secure, checkResponse)
  , Response, httpLbs, newManager
  , parseRequest, responseBody, responseStatus, responseTimeoutMicro
  , setQueryString
  )
import Network.HTTP.Client.TLS (tlsManagerSettings)
import Network.HTTP.Types.Status (statusCode)
import Network.HTTP.Types.URI (encodePathSegments)
import System.Environment (getArgs, lookupEnv, withArgs)
import Test.Hspec

import Alpaca.Endpoint
import Alpaca.MarketData.Common
import qualified Alpaca.MarketData.CorporateActions as CA
import Alpaca.MarketData.Crypto
import qualified Alpaca.MarketData.EventContracts as EC
import Alpaca.MarketData.News
import Alpaca.MarketData.Options
import Alpaca.MarketData.Screener
import Alpaca.MarketData.Stocks
import Alpaca.Models (PageToken (..))

data Credentials = Credentials
  { keyId :: BS.ByteString
  , secret :: BS.ByteString
  }

data Access = Required | EntitlementDependent

dataHost :: String
dataHost = Text.unpack (restBaseUrl MarketProduction)

main :: IO ()
main = do
  args <- getArgs
  case args of
    ["--safety-only"] -> withArgs [] $ getCurrentTime >>= hspec . harnessSafety
    _ -> liveChecks

liveChecks :: IO ()
liveChecks = do
  enabled <- lookupEnv "ALPACA_MARKET_DATA_API_LIVE"
  unless (enabled == Just "1") $
    fail "Live Alpaca tests are disabled. Use bash scripts/test-alpaca.sh."
  credentials <- readCredentials
  contractSymbol <- lookupEnv "ALPACA_MARKET_DATA_API_OPTION_SYMBOL"
  now <- getCurrentTime
  manager <- newManager tlsManagerSettings
  hspec $ do
    harnessSafety now

    describe "Public crypto historical data (no credentials needed)" $ do
      it "decodes BTC/USD hourly bars" $ do
        endpoint <- requireBuilder $ cryptoBars Us (recentMarketQuery now ["BTC/USD"]) (Hours 1)
        page <- checkRequired manager credentials endpoint
        assertSymbolData "BTC/USD" (symbolPageData $ unBarsPage page)
      it "decodes BTC/USD trades" $ do
        endpoint <- requireBuilder $ cryptoTrades Us (recentMarketQuery now ["BTC/USD"])
        page <- checkRequired manager credentials endpoint
        assertSymbolData "BTC/USD" (symbolPageData $ unTradesPage page)
      it "decodes BTC/USD quotes" $ do
        endpoint <- requireBuilder $ cryptoQuotes Us (recentMarketQuery now ["BTC/USD"])
        page <- checkRequired manager credentials endpoint
        assertSymbolData "BTC/USD" (symbolPageData $ unQuotesPage page)

    describe "Entitlement-dependent market data" $ do
      it "decodes IEX stock bars when accessible" $ withCredentials credentials $ \creds -> do
        endpoint <- requireBuilder $ stockBars
          (recentMarketQuery now ["AAPL"]) Day [] (Just Iex)
        maybePage <- checkEndpoint EntitlementDependent manager (Just creds) endpoint
        case maybePage of
          Nothing -> pure ()
          Just page -> assertSymbolData "AAPL" (symbolPageData $ unBarsPage page)
      it "decodes recent news when accessible" $ withCredentials credentials $ \creds -> do
        let request = NewsQuery (Just $ addUTCTime (-7*86400) now)
              (Just $ addUTCTime (-900) now) [] (Just Desc)
              (Just 1) Nothing Nothing Nothing
        endpoint <- requireBuilder $ newsArticles request
        void $ checkEndpoint EntitlementDependent manager (Just creds) endpoint
      it "decodes options bars when an OCC symbol is supplied and accessible" $
        withCredentials credentials $ \creds ->
          case contractSymbol of
            Nothing -> pendingWith "Set ALPACA_MARKET_DATA_API_OPTION_SYMBOL for an active OCC option contract"
            Just symbol -> do
              endpoint <- requireBuilder $ optionBars
                (recentMarketQuery now [Text.pack symbol]) Day
              maybePage <- checkEndpoint EntitlementDependent manager (Just creds) endpoint
              case maybePage of
                Nothing -> pure ()
                Just page -> assertSymbolData symbol (symbolPageData $ unBarsPage page)

harnessSafety :: UTCTime -> Spec
harnessSafety now =
  describe "Harness safety (no network)" $ do
    it "URL-encodes symbols, uses HTTPS, and refuses redirects" $ do
      endpoint <- requireBuilder $ cryptoBars Us
        (recentMarketQuery now ["BTC/USD"]) (Hours 1)
      request <- requestFor Nothing endpoint
      host request `shouldBe` "data.alpaca.markets"
      secure request `shouldBe` True
      method request `shouldBe` "GET"
      redirectCount request `shouldBe` 0
      BS8.isInfixOf "symbols=BTC%2FUSD" (queryString request)
        `shouldBe` True
    it "refuses write operations even if given an endpoint" $ do
      endpoint <- requireBuilder $ cryptoTrades Us (recentMarketQuery now ["BTC/USD"])
      let refused candidate = do
            result <- try (requestFor Nothing candidate) :: IO (Either IOException Request)
            either (const True) (const False) result `shouldBe` True
      refused endpoint { endpointMethod = DELETE }
      refused endpoint { endpointBody = JsonBody () }
    stockWire
    basicWire
    eventWire

eventWire :: Spec
eventWire = describe "Event contracts and corporate actions encoded GETs" $ do
  let symbols = ["k-A/B","K%"]
      day = fromGregorian 2036 2 29
      start = UTCTime day 0
      end = UTCTime day 10.123456789
      token = Just (PageToken "x+/=%")
      q = EC.EventHistory EC.Kalshi symbols start (Just end) (Just 10000) (Just Desc) token
      pricing = "symbols=k-A%2FB%2CK%25&exchange=kalshi"
      date = "2036-02-29T00%3A00%3A10.123456789Z"
      page = "&page_token=x%2B%2F%3D%25"
      history = pricing <> "&start=2036-02-29T00%3A00%3A00Z&end=" <> date <> "&limit=10000" <> page <> "&sort=desc"
      catalog f = EC.CatalogQuery [EC.Kalshi] symbols ["Air Show","Sky"] f (Just 5000) token
      discovery = "exchanges=kalshi&symbols=k-A%2FB%2CK%25&categories=Air%20Show%2CSky"
      next = "&limit=5000" <> page
      contracts = EC.ContractFilters [EC.Inactive,EC.Active,EC.Closed,EC.Settled] ["A","B"] ["S"] (Just end)
      events = EC.EventFilters ["S","T"] (Just False) (Just True)
      actions = CA.ActionFilters symbols ["123","789"] [CA.PartialCallType,CA.UnitSplitType]
        (Just CA.NonUS) (Just day) (Just day) (Just CA.AllData)
      wire operation built expectedPath expectedQuery = it operation $ do
        endpoint <- requireBuilder built
        request <- requestFor Nothing endpoint
        (secure request,host request,method request) `shouldBe` (True,"data.alpaca.markets","GET")
        path request `shouldBe` expectedPath
        queryString request `shouldBe` ("?" <> expectedQuery)
  wire "EventContractBars" (EC.eventContractBars q (Hours 4))
    "/v1/event_contracts/bars" (history <> "&timeframe=4Hour")
  wire "EventContractQuotes" (EC.eventContractQuotes q) "/v1/event_contracts/quotes" history
  wire "EventContractTrades" (EC.eventContractTrades q) "/v1/event_contracts/trades" history
  wire "EventContractLatestBars" (EC.eventContractLatestBars EC.Kalshi symbols)
    "/v1/event_contracts/latest/bars" pricing
  wire "EventContractLatestQuotes" (EC.eventContractLatestQuotes EC.Kalshi symbols)
    "/v1/event_contracts/latest/quotes" pricing
  wire "EventContractLatestTrades" (EC.eventContractLatestTrades EC.Kalshi symbols)
    "/v1/event_contracts/latest/trades" pricing
  wire "EventContractSnapshots" (EC.eventContractSnapshots EC.Kalshi symbols)
    "/v1/event_contracts/snapshots" pricing
  wire "ListEventContractCategories" (Right (EC.listEventContractCategories [EC.Kalshi]))
    "/v1/event_contracts/categories" "exchanges=kalshi"
  wire "ListEventContractContracts" (EC.listEventContractContracts (catalog contracts))
    "/v1/event_contracts/contracts" (discovery <> "&status=inactive%2Cactive%2Cclosed%2Csettled"
      <> "&event_symbols=A%2CB&series_symbols=S&settlement_ts_after=" <> date <> next)
  wire "ListEventContractEvents" (EC.listEventContractEvents (catalog events))
    "/v1/event_contracts/events" (discovery <> "&series_symbols=S%2CT&has_open_contracts=false&include_contracts=true" <> next)
  wire "ListEventContractSeries" (EC.listEventContractSeries (catalog (EC.SeriesFilters ["a b","Ab"])))
    "/v1/event_contracts/series" (discovery <> "&tags=a%20b%2CAb" <> next)
  wire "CorporateActions" (CA.corporateActions (CA.ActionQuery (CA.ByFilters actions) (Just 1000) token (Just Asc)))
    "/v1/corporate-actions" ("symbols=k-A%2FB%2CK%25&cusips=123%2C789&types=partial_call%2Cunit_split"
      <> "&region=non_us&start=2036-02-29&end=2036-02-29&data_quality=all&limit=1000" <> page <> "&sort=asc")

-- Exercise all optional keys and single escaping through the public
-- endpoint representation and the integration harness's normal encoder.
basicWire :: Spec
basicWire = describe "Crypto, options, news and screener encoded GETs" $ do
  let pairs = ["LO/P","HI/Q"]
      contracts = ["LO320409P00025000","HI320409C00030000"]
      day = fromGregorian 2032 4 2
      end = AtUTC (UTCTime day 12.123456789)
      token = Just (PageToken "x+/=%")
      history symbols = HistoryQuery symbols (Just (DateOnly day)) (Just end)
        (Just 10000) (Just Asc) token
      since = SnapshotQuery (Just Indicative) (Just end) (Just 1000) token
      filters = ChainFilters (Just Put) (Just 25.000000000000000001) (Just 30.75)
        (Just (fromGregorian 2032 4 9)) (Just day) (Just (fromGregorian 2032 4 30)) (Just "L/O")
      pairKeys = "symbols=LO%2FP%2CHI%2FQ"
      contractKeys = "symbols=LO320409P00025000%2CHI320409C00030000"
      bounds = "start=2032-04-02&end=2032-04-02T00%3A00%3A12.123456789Z"
      resume = "&page_token=x%2B%2F%3D%25"
      page = "&" <> bounds <> "&limit=10000&sort=asc" <> resume
      feed = "&feed=indicative"
      updates = "feed=indicative&updated_since=2032-04-02T00%3A00%3A12.123456789Z&limit=1000" <> resume
      wire operation built expectedPath expectedQuery = it operation $ do
        endpoint <- requireBuilder built
        request <- requestFor Nothing endpoint
        method request `shouldBe` "GET"
        requestHeaders request `shouldBe` [("Accept","application/json")]
        path request `shouldBe` expectedPath
        queryString request `shouldBe` (if BS.null expectedQuery then "" else "?" <> expectedQuery)
  wire "CryptoBars" (cryptoBarsWith Us (history pairs) (Minutes 59))
    "/v1beta3/crypto/us/bars" (pairKeys <> page <> "&timeframe=59Min")
  wire "CryptoTrades" (cryptoTradesWith Eu1 (history pairs))
    "/v1beta3/crypto/eu-1/trades" (pairKeys <> page)
  wire "CryptoQuotes" (cryptoQuotesWith Us1 (history pairs))
    "/v1beta3/crypto/us-1/quotes" (pairKeys <> page)
  wire "CryptoLatestBars" (cryptoLatestBars Us2 pairs) "/v1beta3/crypto/us-2/latest/bars" pairKeys
  wire "CryptoLatestQuotes" (cryptoLatestQuotes Eu1 pairs) "/v1beta3/crypto/eu-1/latest/quotes" pairKeys
  wire "CryptoLatestTrades" (cryptoLatestTrades Us1 pairs) "/v1beta3/crypto/us-1/latest/trades" pairKeys
  wire "CryptoLatestOrderbooks" (cryptoLatestOrderbooks Bs1 pairs)
    "/v1beta3/crypto/bs-1/latest/orderbooks" pairKeys
  wire "CryptoSnapshots" (cryptoSnapshots Us pairs) "/v1beta3/crypto/us/snapshots" pairKeys
  wire "optionBars" (optionBarsWith (history contracts) (Months 12))
    "/v1beta1/options/bars" (contractKeys <> page <> "&timeframe=12Month")
  wire "OptionTrades" (optionTradesWith (history contracts)) "/v1beta1/options/trades"
    (contractKeys <> page)
  wire "OptionLatestQuotes" (optionLatestQuotes contracts (Just Indicative))
    "/v1beta1/options/quotes/latest" (contractKeys <> feed)
  wire "OptionLatestTrades" (optionLatestTrades contracts (Just Indicative))
    "/v1beta1/options/trades/latest" (contractKeys <> feed)
  wire "OptionSnapshots" (optionSnapshots contracts since)
    "/v1beta1/options/snapshots" (contractKeys <> "&" <> updates)
  wire "OptionChain" (optionChain "L/O%" since filters)
    "/v1beta1/options/snapshots/L%2FO%25" (updates
      <> "&type=put&strike_price_gte=25.000000000000000001&strike_price_lte=30.75"
      <> "&expiration_date=2032-04-09&expiration_date_gte=2032-04-02&expiration_date_lte=2032-04-30"
      <> "&root_symbol=L%2FO")
  wire "OptionMetaConditions" (Right (optionMetaConditions OptionQuoteTick))
    "/v1beta1/options/meta/conditions/quote" ""
  wire "OptionMetaExchanges" (Right optionMetaExchanges) "/v1beta1/options/meta/exchanges" ""
  wire "News" (newsArticlesWith ((history ["LO","HI"]) { historyLimit = Just 50 })
    (NewsContent (Just False) (Just True))) "/v1beta1/news"
    (bounds <> "&symbols=LO%2CHI&sort=asc&limit=50&include_content=false&exclude_contentless=true" <> resume)
  wire "MostActives" (mostActives (Just ByTrades) (Just 100))
    "/v1beta1/screener/stocks/most-actives" "by=trades&top=100"
  wire "Movers" (movers Crypto (Just 50)) "/v1beta1/screener/crypto/movers" "top=50"


-- Exercise the existing encoder, including segment and query escaping,
-- without opening a connection. Expected wire values are independent literals.
stockWire :: Spec
stockWire = describe "US stocks v2 encoded GETs" $ do
  let many = ["KI/P","OLD"]
      one = "KI/P"
      history = defaultStockHistory
        { stockStart = Just (OnDate (fromGregorian 2020 1 1))
        , stockEnd = Just (OnDate (fromGregorian 2020 1 3))
        , stockLimit = Just 10000, stockSort = Just Desc
        , stockPageToken = Just (PageToken "p+/=%")
        , stockAsOf = Just NoMapping, stockFeed = Just Sip, stockCurrency = Just "EUR" }
      bars = [Split, SpinOff]
      current = LatestOptions (Just DelayedSip) (Just "CAD")
      symbols = "symbols=KI%2FP%2COLD&"
      window = "start=2020-01-01&end=2020-01-03&limit=10000&sort=desc&page_token=p%2B%2F%3D%25&"
      barKeys = "timeframe=1Hour&adjustment=split%2Cspin-off&"
      filters = "asof=-&feed=sip&currency=EUR"
      recent = "feed=delayed_sip&currency=CAD"
      wire operation built expectedPath expectedQuery = it operation $ do
        endpoint <- requireBuilder built
        request <- requestFor Nothing endpoint
        method request `shouldBe` "GET"
        path request `shouldBe` ("/v2/stocks/" <> expectedPath)
        queryString request `shouldBe` ("?" <> expectedQuery)
  wire "StockAuctions" (stockAuctions many history) "auctions" (symbols <> window <> filters)
  wire "StockAuctionSingle" (stockAuctionSingle one history) "KI%2FP/auctions" (window <> filters)
  wire "StockBars" (stockBarsWith many history (Hours 1) bars) "bars"
    (symbols <> window <> barKeys <> filters)
  wire "StockBarSingle" (stockBarSingle one history (Hours 1) bars) "KI%2FP/bars"
    (window <> barKeys <> filters)
  wire "StockQuotes" (stockQuotesWith many history) "quotes" (symbols <> window <> filters)
  wire "StockQuoteSingle" (stockQuoteSingle one history) "KI%2FP/quotes" (window <> filters)
  wire "StockTrades" (stockTradesWith many history) "trades" (symbols <> window <> filters)
  wire "StockTradeSingle" (stockTradeSingle one history) "KI%2FP/trades" (window <> filters)
  wire "StockLatestBars" (stockLatestBars many current) "bars/latest" (symbols <> recent)
  wire "StockLatestBarSingle" (stockLatestBarSingle one current) "KI%2FP/bars/latest" recent
  wire "StockLatestQuotes" (stockLatestQuotes many current) "quotes/latest" (symbols <> recent)
  wire "StockLatestQuoteSingle" (stockLatestQuoteSingle one current) "KI%2FP/quotes/latest" recent
  wire "StockLatestTrades" (stockLatestTrades many current) "trades/latest" (symbols <> recent)
  wire "StockLatestTradeSingle" (stockLatestTradeSingle one current) "KI%2FP/trades/latest" recent
  wire "StockSnapshots" (stockSnapshots many current) "snapshots" (symbols <> recent)
  wire "StockSnapshotSingle" (stockSnapshotSingle one current) "KI%2FP/snapshot" recent
  wire "StockMetaConditions" (Right (stockMetaConditions TradeTick TapeC))
    "meta/conditions/trade" "tape=C"
  wire "StockMetaExchanges" (Right (stockMetaExchanges (Just (Latest Iex))))
    "meta/exchanges" "feed=iex"

-- | Credentials are optional as a pair. Incomplete configuration is a failure,
-- not a hidden/pending authentication check.
readCredentials :: IO (Maybe Credentials)
readCredentials = do
  key <- lookupEnv "APCA_API_KEY_ID"
  value <- lookupEnv "APCA_API_SECRET_KEY"
  case (key, value) of
    (Nothing, Nothing) -> pure Nothing
    (Just k, Just v) | not (null k || null v) ->
      pure $ Just $ Credentials (BS8.pack k) (BS8.pack v)
    _ -> fail "Set both APCA_API_KEY_ID and APCA_API_SECRET_KEY, or neither."

withCredentials :: Maybe Credentials -> (Credentials -> Expectation) -> Expectation
withCredentials Nothing _ =
  pendingWith "Market Data credentials absent (APCA_API_KEY_ID and APCA_API_SECRET_KEY)"
withCredentials (Just credentials) action = action credentials

recentMarketQuery :: UTCTime -> [Text] -> MarketQuery
recentMarketQuery now symbols =
  MarketQuery symbols (Just $ addUTCTime (-7*86400) now)
    (Just $ addUTCTime (-900) now) (Just 3) (Just Desc) Nothing

-- | We validate the endpoint *before* issuing any HTTP call.
requireBuilder :: Either Text a -> IO a
requireBuilder = either (fail . Text.unpack) pure

-- | Only accept existing GET/NoBody endpoint descriptions. The destination
-- is fixed here so credentials cannot be directed to an arbitrary host.
requestFor :: Maybe Credentials -> Endpoint () a -> IO Request
requestFor credentials endpoint = do
  case (endpointMethod endpoint, endpointBody endpoint) of
    (GET, NoBody) -> pure ()
    _ -> fail "Integration tests prohibit non-GET operations and request bodies"
  request <- parseRequest dataHost
  let headers =
        [("Accept", "application/json")]
        ++ maybe [] (\c -> [("APCA-API-KEY-ID", keyId c),
                              ("APCA-API-SECRET-KEY", secret c)]) credentials
      query = [(encodeUtf8 key, Just $ encodeUtf8 value)
              | (key, value) <- endpointQuery endpoint]
  pure $ setQueryString query request
    { method = "GET"
    , path = LBS.toStrict $ toLazyByteString $
        encodePathSegments $ endpointPath endpoint
    , requestHeaders = headers
    , responseTimeout = responseTimeoutMicro (15 * 1000000)
    , redirectCount = 0  -- never forward credentials to a redirected host
    , checkResponse = \_ _ -> pure ()
    }

fetch :: Manager -> Maybe Credentials -> Endpoint () a
      -> IO (Int, BS.ByteString)
fetch manager credentials endpoint = do
  request <- requestFor credentials endpoint
  result <- try (httpLbs request manager)
    :: IO (Either HttpException (Response LBS.ByteString))
  case result of
    -- Do not print the exception: it may render Request with credential headers.
    Left _ -> fail "Alpaca HTTPS connection failed or timed out (details withheld)"
    Right response -> pure
      (statusCode $ responseStatus response, LBS.toStrict $ responseBody response)

checkRequired :: FromJSON a => Manager -> Maybe Credentials
              -> Endpoint () a -> IO a
checkRequired manager credentials endpoint = do
  outcome <- checkEndpoint Required manager credentials endpoint
  case outcome of
    Nothing -> fail "Internal error: a required check was skipped"
    Just result -> pure result

checkEndpoint :: FromJSON a => Access -> Manager -> Maybe Credentials
              -> Endpoint () a -> IO (Maybe a)
checkEndpoint access manager credentials endpoint = do
  (status, bytes) <- fetch manager credentials endpoint
  case (access, status) of
    (_, 429) -> do
      pendingWith "Alpaca HTTP 429: rate limit exhausted; no contract assertion made"
      pure Nothing
    (EntitlementDependent, 403) -> do
      pendingWith "Alpaca HTTP 403: market-data access unavailable or forbidden"
      pure Nothing
    _ -> case decodeHttpResponse endpoint status bytes of
      Right model -> pure (Just model)
      Left (UnexpectedStatus code _) ->
        fail ("Alpaca returned unexpected HTTP " ++ show code
              ++ " (response body withheld)")
      Left (InvalidJson _) ->
        fail "Alpaca response did not match Alpaca's typed JSON model (body withheld)"
      Left UnexpectedBody ->
        fail "Alpaca response violated the expected empty-body contract"

assertSymbolData :: String -> Map.Map Text [a] -> Expectation
assertSymbolData symbol records =
  case Map.lookup (Text.pack symbol) records of
    Just values | not (null values) -> pure ()
    _ -> expectationFailure "No data for expected symbol"
