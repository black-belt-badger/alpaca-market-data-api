{-# LANGUAGE OverloadedStrings #-}

module CorporateActionsSpec (spec) where

import Control.Monad (foldM, forM_)
import qualified Data.ByteString as BS
import Data.Either (isLeft, isRight)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.Map.Strict as Map
import Data.Scientific (Scientific)
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Text.Encoding (encodeUtf8)
import Data.Time (Day, UTCTime (..), fromGregorian)
import Test.Hspec

import Alpaca.Decimal (parseDecimal)
import Alpaca.Endpoint
import Alpaca.MarketData.Common
import Alpaca.MarketData.CorporateActions
import Alpaca.Models (PageToken (..))
import Alpaca.Streaming.CorporateActions

day :: Int -> Day
day = fromGregorian 2036 4

now :: UTCTime
now = UTCTime (day 8) 0.123456789

uuid, firstId, secondId, thirdId :: Text
uuid = "48110000-0000-4000-8000-000000000033"
firstId  = "00000000010000000000000001"
secondId = "00000000010000000000000002"
thirdId  = "00000000020000000000000000"

valid :: Either Text a -> a
valid = either (error . show) id

-- Every variant has independent REST group, SSE tag stem, required field
-- to remove, and expected typed details. A/B/C stand for different exact
-- amounts, inserted as JSON numbers on REST and JSON strings on the stream.
fixtures :: a -> a -> a -> [(ActionType,Text,Text,Text,Text,ActionDetails a)]
fixtures a b c =
  [ (CapitalGainsDistributionType,"capital_gains_distributions","capital_gains_distribution","symbol",
     base <> ex <> ",\"long_term_rate\":@A,\"short_term_rate\":@B",
     CapitalGainsDistribution kite (Just (day 3)) dates (Combined a b))
  , (CashDividendType,"cash_dividends","cash_dividend","foreign",
     base <> ex <> ",\"rate\":@B,\"special\":true,\"foreign\":false,\"sub_type\":\"interest\""
       <> ",\"due_bill_on_date\":\"2036-04-04\",\"due_bill_off_date\":\"2036-04-07\"",
     CashDividend kite (Just (day 3)) dates b True False (Just Interest) (Just (day 4)) (Just (day 7)))
  , (CashMergerType,"cash_mergers","cash_merger","acquiree_symbol",
     seller <> effective <> ",\"acquirer_symbol\":\"B\",\"rate\":@A",
     CashMerger kite (Just "B") Nothing Nothing a (day 5) pay)
  , (ForwardSplitType,"forward_splits","forward_split","new_rate",
     base <> ex <> ",\"old_rate\":@A,\"new_rate\":@B,\"due_bill_redemption_date\":\"2036-04-08\"",
     ForwardSplit kite (Just (day 3)) dates a b (Just (day 8)))
  , (NameChangeType,"name_changes","name_change","old_symbol",
     old <> new, NameChange kite wing)
  , (PartialCallType,"partial_calls","equity_partial_call","symbol",
     "\"symbol\":\"K\",\"price\":@C,\"dividend_rate\":@A,\"lottery_type\":\"supplemental\""
       <> ",\"lottery_date\":\"2036-04-02\",\"results_publication_date\":\"2036-04-03\"",
     PartialCall "K" Nothing Nothing (PaymentDates Nothing Nothing) (Just c) (Just a)
       (Just Supplemental) (Just (day 2)) (Just (day 3)))
  , (RedemptionType,"redemptions","redemption","rate",
     base <> ",\"rate\":@A", Redemption kite a Nothing)
  , (ReorganizationType,"reorganizations","reorganization","effective_date",
     base <> effective <> ",\"cash_rate\":@C,\"stock_movements\":[{\"symbol\":\"W\","
       <> "\"cusip\":\"222\",\"isin\":\"W2\",\"source_rate\":@A,\"new_rate\":@B},"
       <> "{" <> base <> ",\"source_rate\":@C,\"new_rate\":@A}]",
     Reorganization kite (day 5) pay (Just c) (Just [Allocation wing b a,Allocation kite a c]))
  , (ReverseSplitType,"reverse_splits","reverse_split","old_rate",
     "\"symbol\":\"K\",\"old_cusip\":\"111\",\"old_isin\":\"\"" <> new <> ex
       <> ",\"old_rate\":@B,\"new_rate\":@A",
     ReverseSplit kite (Just "W") (Just "222") (Just "W2") b a (Just (day 3)) dates)
  , (RightsDistributionType,"rights_distributions","rights_distribution","payable_date",
     source <> new <> ex <> ",\"rate\":@A,\"expiration_date\":\"2036-04-09\"",
     RightsDistribution kite wing a (Just (day 3)) (day 6) (Just (day 2)) (Just (day 9)))
  , (SpinOffType,"spin_offs","spin_off","source_rate",
     source <> new <> ex <> ",\"source_rate\":@C,\"new_rate\":@B",
     SpinOff kite wing c b (Just (day 3)) dates Nothing)
  , (StockAndCashMergerType,"stock_and_cash_mergers","stock_and_cash_merger","cash_rate",
     merger <> ",\"cash_rate\":@C", StockAndCashMerger wing b kite a c (day 5) pay)
  , (StockDividendType,"stock_dividends","stock_dividend","rate",
     base <> ex <> ",\"rate\":@B,\"additional_rate\":@C",
     StockDividend kite (Just (day 3)) dates b (Just c))
  , (StockMergerType,"stock_mergers","stock_merger","acquirer_rate",
     merger, StockMerger wing b kite a (day 5) pay)
  , (UnitSplitType,"unit_splits","unit_split","alternate_rate",
     old <> new <> effective <> ",\"old_rate\":@A,\"new_rate\":@B,"
       <> "\"alternate_symbol\":\"L\",\"alternate_cusip\":\"333\",\"alternate_rate\":@C",
     UnitSplit kite a wing b (Security "L" (Just "333") Nothing) c (day 5) pay)
  , (WorthlessRemovalType,"worthless_removals","worthless_removal","symbol",
     base,WorthlessRemoval kite)
  ]
  where
    kite = Security "K" (Just "111") (Just "")
    wing = Security "W" (Just "222") (Just "W2")
    pay = Just (day 6)
    dates = PaymentDates (Just (day 2)) pay
    base = "\"symbol\":\"K\",\"cusip\":\"111\",\"isin\":\"\""
    old = "\"old_symbol\":\"K\",\"old_cusip\":\"111\",\"old_isin\":\"\""
    new = ",\"new_symbol\":\"W\",\"new_cusip\":\"222\",\"new_isin\":\"W2\""
    ex = ",\"ex_date\":\"2036-04-03\",\"record_date\":\"2036-04-02\",\"payable_date\":\"2036-04-06\""
    effective = ",\"effective_date\":\"2036-04-05\",\"payable_date\":\"2036-04-06\""
    seller = "\"acquiree_symbol\":\"K\",\"acquiree_cusip\":\"111\",\"acquiree_isin\":\"\""
    source = "\"source_symbol\":\"K\",\"source_cusip\":\"111\",\"source_isin\":\"\""
    merger = seller <> effective <> ",\"acquirer_symbol\":\"W\",\"acquirer_cusip\":\"222\","
      <> "\"acquirer_isin\":\"W2\",\"acquiree_rate\":@A,\"acquirer_rate\":@B"

render :: (Text -> Text) -> Text -> Text
render f = Text.replace "@A" (f "1.25") . Text.replace "@B" (f "2.0000000000000000007")
         . Text.replace "@C" (f "0.0760")

quoted :: Text -> Text
quoted x = "\"" <> x <> "\""

payload :: Text -> Text
payload fields = "{\"id\":" <> quoted uuid <> ",\"process_date\":\"2036-04-08\",\"currency\":\"\"," <> fields <> "}"

rest :: Text -> Text -> Text
rest group fields = "{\"corporate_actions\":{" <> quoted group <> ":[" <> payload fields
  <> "]},\"next_page_token\":null}"

envelope :: Text -> Text -> Text
envelope tag fields = "{\"event_id\":" <> quoted firstId <> ",\"at\":\"2036-04-08T00:00:00.123456789Z\","
  <> "\"action\":\"insert\",\"region\":\"us\",\"event_type\":" <> quoted (tag <> "_corporateaction_event")
  <> ",\"ca\":" <> payload fields <> "}"

redemptionEvent :: Text
redemptionEvent = envelope "redemption" "\"symbol\":\"ŁK\",\"cusip\":\"11\",\"rate\":\"2.30\""

decode :: Text -> Either Text [ActionEvent]
decode = decodeActionRecord . SSERecord "message" ""

spec :: Spec
spec = do
  let endpoint = valid (corporateActions defaultActionQuery)
      parseRest = decodeHttpResponse endpoint 200 . encodeUtf8
      caId = valid (parseActionId uuid)
      decimal = valid . parseDecimal
      numbers = fixtures (1.25 :: Scientific) 2.0000000000000000007 0.076
      strings = fixtures (decimal "1.25") (decimal "2.0000000000000000007") (decimal "0.0760")
      emitId = valid (parseEventId firstId)
      token = Just (PageToken "go+/=%")
  describe "CorporateActions" $ do
    it "rejects ambiguous event identities before yielding a checkpoint" $
      decode ("{\"event_id\":\"99\"," <> Text.drop 1 redemptionEvent)
        `shouldBe` Left "duplicate JSON object key"
    it "uses the REST origins and omits defaults" $ do
      restBaseUrl MarketProduction `shouldBe` "https://data.alpaca.markets"
      restBaseUrl MarketSandbox `shouldBe` "https://data.sandbox.alpaca.markets"
      endpoint `shouldBe` Endpoint GET ["v1","corporate-actions"] [] NoBody (JsonResponse 200)
      decodeHttpResponse endpoint 403 "{}" `shouldBe` Left (UnexpectedStatus 403 Nothing)
    it "keeps ID-only selection separate and continues an empty page" $ do
      let extra = "00000000-0000-4000-8000-000000000044"
          q = ActionQuery (ByIds (caId :| [valid (parseActionId extra)])) (Just 1) Nothing (Just Desc)
          page = parseRest "{\"corporate_actions\":{},\"next_page_token\":\"go+/=%\"}"
      fmap endpointQuery (corporateActions q) `shouldBe`
        Right [("ids",uuid <> "," <> extra),("limit","1"),("sort","desc")]
      fmap (\p -> nextActionPage p q) page `shouldBe` Right (Just q { actionPageToken = token })
      fmap (\p -> nextActionPage p q) (parseRest "{\"corporate_actions\":{},\"next_page_token\":null}")
        `shouldBe` Right Nothing
      forM_ ["",uuid <> " ","bad-id",Text.replace "4811" "Z811" uuid] $ \x ->
        parseActionId x `shouldSatisfy` isLeft
    it "keeps complete and all distinct, including empty CUSIP data and partial calls" $ do
      let query quality = defaultActionQuery { actionSelection = ByFilters
            defaultActionFilters { actionQuality = Just quality, actionRegion = Just US } }
      fmap endpointQuery (corporateActions (query Complete)) `shouldBe`
        Right [("region","us"),("data_quality","complete")]
      fmap endpointQuery (corporateActions (query AllData)) `shouldBe`
        Right [("region","us"),("data_quality","all")]
      parseRest (rest "partial_calls" "\"symbol\":\"K\"") `shouldSatisfy` isRight
      parseRest (rest "worthless_removals" "\"symbol\":\"K\",\"cusip\":\"\"") `shouldSatisfy` isRight
    it "retains incomplete dividends, complete siblings and the cursor under either quality" $ do
      let dividend = "\"symbol\":\"K\",\"special\":false,\"foreign\":false,\"rate\":0.75"
          cusip = ",\"cusip\":\"111\""
          ex = ",\"ex_date\":\"2036-04-03\""
          other = "00000000-0000-4000-8000-000000000045"
          page suffix = encodeUtf8 ("{\"corporate_actions\":{\"cash_dividends\":["
            <> payload (dividend <> cusip <> ex) <> ","
            <> Text.replace uuid other (payload (dividend <> suffix)) <> "]},\"next_page_token\":\"go+/=%\"}")
          row ident code date = CorporateAction ident (day 8) (Just "")
            (CashDividend (Security "K" code Nothing) date (PaymentDates Nothing Nothing)
              0.75 False False Nothing Nothing Nothing)
          full = row caId (Just "111") (Just (day 3))
          partial = row (valid (parseActionId other))
      forM_ [Complete,AllData] $ \quality -> do
        let q = defaultActionQuery { actionSelection = ByFilters
                  defaultActionFilters { actionQuality = Just quality } }
            readPage = decodeHttpResponse (valid (corporateActions q)) 200 . page
        forM_ [(cusip,partial (Just "111") Nothing),(ex,partial Nothing (Just (day 3))),
               (",\"cusip\":\"\"",partial (Just "") Nothing),("",partial Nothing Nothing)] $ \(suffix,expected) -> do
          readPage suffix `shouldBe` Right (ActionPage (Map.singleton CashDividendType [full,expected]) mempty token)
          fmap (\p -> nextActionPage p q) (readPage suffix) `shouldBe` Right (Just q { actionPageToken = token })
        forM_ [",\"cusip\":1",",\"ex_date\":null",",\"ex_date\":\"2036-04-31\""] $ \bad ->
          readPage bad `shouldSatisfy` isLeft
      let wire = Text.replace "0.75" "\"0.75\"" dividend
      decode (envelope "cash_dividend" (wire <> cusip <> ex)) `shouldSatisfy` isRight
      forM_ [cusip,ex,""] $ \suffix ->
        decode (envelope "cash_dividend" (wire <> suffix)) `shouldSatisfy` isLeft
    it "rejects inverted days, bad inputs and invalid pagination" $ do
      let filtered f = corporateActions defaultActionQuery { actionSelection = ByFilters f }
      filtered defaultActionFilters { actionStart = Just (day 3), actionEnd = Just (day 3) }
        `shouldSatisfy` isRight
      forM_ [defaultActionFilters { actionStart = Just (day 3), actionEnd = Just (day 2) },
             defaultActionFilters { actionStart = Just (fromGregorian 10000 1 1) },
             defaultActionFilters { actionSymbols = [""] }, defaultActionFilters { actionCusips = ["a,b"] }]
        $ \f -> filtered f `shouldSatisfy` isLeft
      forM_ [0,1001] $ \n -> corporateActions defaultActionQuery { actionLimit = Just n } `shouldSatisfy` isLeft
      corporateActions defaultActionQuery { actionPageToken = Just (PageToken "") } `shouldSatisfy` isLeft
      forM_ ["{}","{\"corporate_actions\":{}}","{\"corporate_actions\":{},\"next_page_token\":\"\"}",
             "{\"corporate_actions\":{\"partial_calls\":null},\"next_page_token\":null}"] $ \body ->
        parseRest body `shouldSatisfy` isLeft
    it "keeps unknown groups separate from empty known groups" $ do
      let body = "{\"corporate_actions\":{\"partial_calls\":[],\"future\":[{}]},\"next_page_token\":null}"
      fmap actionGroups (parseRest body) `shouldBe` Right (Map.singleton PartialCallType [])
      fmap otherActionGroups (parseRest body) `shouldNotBe` Right mempty
    it "covers every filter literal independently" $ do
      let kinds = [minBound..maxBound]
          q = defaultActionQuery { actionSelection = ByFilters defaultActionFilters { actionTypes = kinds } }
      map (\(kind,_,_,_,_,_) -> kind) numbers `shouldBe` kinds
      fmap endpointQuery (corporateActions q) `shouldBe` Right
        [("types",Text.intercalate "," [Text.dropEnd 1 g | (_,g,_,_,_,_) <- numbers])]
    forM_ numbers $ \(kind,group,_,key,fields,details) ->
      it ("decodes numeric " ++ Text.unpack group ++ " and enforces the variant") $ do
        let body = rest group (render id fields)
        parseRest body `shouldBe` Right (ActionPage (Map.singleton kind
          [CorporateAction caId (day 8) (Just "") details]) mempty Nothing)
        parseRest (Text.replace (quoted key) "\"removed\"" body) `shouldSatisfy` isLeft
    it "rejects wrong numeric encodings, malformed dates and invalid optional fields" $ do
      forM_ [rest "redemptions" "\"symbol\":\"K\",\"cusip\":\"1\",\"rate\":\"1.0\"",
             rest "partial_calls" "\"symbol\":\"K\",\"lottery_type\":\"other\"",
             rest "partial_calls" "\"symbol\":\"K\",\"lottery_date\":\"2036-02-31\"",
             rest "partial_calls" "\"symbol\":\"K\",\"isin\":null",
             rest "capital_gains_distributions" "\"symbol\":\"K\",\"cusip\":\"1\",\"ex_date\":\"2036-01-03\""]
        $ \body -> parseRest body `shouldSatisfy` isLeft

  describe "SubscribeToCorporateActionsEventsSSE payloads" $ do
    forM_ strings $ \(kind,_,tag,key,fields,details) ->
      it ("checks " ++ Text.unpack tag ++ " and all typed fields") $ do
        let body = envelope tag (render quoted fields)
            expected = ActionEvent emitId now Insert EventUS kind (CorporateAction caId (day 8) (Just "") details)
        eventTypeText kind `shouldBe` tag <> "_corporateaction_event"
        decode body `shouldBe` Right [expected]
        decode ("[" <> body <> "]") `shouldBe` Right [expected]
        decode (Text.replace (quoted key) "\"removed\"" body) `shouldSatisfy` isLeft
    it "rejects unknown discriminators, malformed envelopes and invalid known payloads" $ do
      forM_ [("redemption","future"),("redemption","cash_dividend"),("insert","merge"),(quoted "us",quoted "all"),
             ("event_type","type"),("event_id","id"),(firstId,"bad"),(uuid,"bad"),(quoted "ca",quoted "body"),
             ("2036-04-08T00:00:00.123456789Z","2036-04-08"),
             ("2036-04-08\"","2036-04-08T00:00:00Z\""),("process_date","d"),
             ("\"2.30\"","2.30"),("2.30","2e3"),("\"currency\":\"\"","\"currency\":null")]
        $ \(needle,value) -> do
          let bad = Text.replace needle value redemptionEvent
          bad `shouldNotBe` redemptionEvent
          decode bad `shouldSatisfy` isLeft
          decode ("[" <> redemptionEvent <> "," <> bad <> "]") `shouldSatisfy` isLeft
      forM_ ["null","1","[null]","{}","{"] $ \bad -> decode bad `shouldSatisfy` isLeft
      let leg = "{\"symbol\":\"K\",\"cusip\":\"A\",\"new_rate\":\"1\",\"source_rate\":\"2\",\"extra\":1}"
      decode (envelope "reorganization" ("\"symbol\":\"K\",\"cusip\":\"1\",\"effective_date\":\"2036-04-02\","
        <> "\"stock_movements\":[" <> leg <> "]")) `shouldSatisfy` isLeft
  requestSpec
  framingSpec

requestSpec :: Spec
requestSpec = describe "SSE requests and replay" $ do
  let build = subscribeToCorporateActionsEventsSSE MarketProduction now
      url = "https://stream.data.alpaca.markets/v1beta1/events/corporate-actions"
      accept = [("Accept","text/event-stream")]
      first = valid (parseEventId firstId)
      second = valid (parseEventId secondId)
      third = valid (parseEventId thirdId)
      filters = liveActions { streamTypes = [CashDividendType,PartialCallType],streamRegion = Just NonUS }
      params = [("type","cash_dividend_corporateaction_event,equity_partial_call_corporateaction_event"),
                ("region","non_us")]
      time = "2036-04-08T00:00:00.123456789Z"
  it "uses the streaming origin, defaults to live and checks the handshake" $ do
    build liveActions `shouldBe` Right (StreamRequest GET url [] accept)
    subscribeToCorporateActionsEventsSSE MarketSandbox now filters `shouldBe` Right
      (StreamRequest GET "https://stream.data.sandbox.alpaca.markets/v1beta1/events/corporate-actions" params accept)
    forM_ [(204,"text/event-stream"),(403,"text/event-stream"),(200,"application/json"),
           (200,"text/event-streaming")] $ \(status,ctype) ->
      isLeft (openActionStream status ctype) `shouldBe` True
    isRight (openActionStream 200 "Text/Event-Stream; charset=utf-8") `shouldBe` True
  it "validates uppercase Crockford, 128 bits and length" $ do
    parseEventId "7ZZZZZZZZZZZZZZZZZZZZZZZZZ" `shouldSatisfy` isRight
    forM_ ["",Text.tail firstId,firstId <> "0","8" <> Text.tail firstId,
           "I","L","O","U","a","-","\n"] $ \bad ->
      parseEventId (if Text.length bad == 1 then Text.init firstId <> bad else bad) `shouldSatisfy` isLeft
  it "keeps inclusive timestamp bounds and rejects mixed, reversed or future replay" $ do
    let bounded = filters { streamReplay = Since now (Just now) }
    build bounded `shouldBe` Right (StreamRequest GET url (params ++ [("since",time),("until",time)]) accept)
    resumeSubscription first bounded `shouldBe` bounded
    build bounded { lastEventId = Just first } `shouldSatisfy` isLeft
    forM_ [Since now (Just (UTCTime (day 7) 0)),Since now (Just (UTCTime (day 8) 1)),
           Since (UTCTime (day 8) 90000) Nothing,SinceId second (Just first)] $ \r ->
      build filters { streamReplay = r } `shouldSatisfy` isLeft
  it "validates the effective inclusive ID bounds at millisecond precision" $ do
    let at = subscribeToCorporateActionsEventsSSE MarketProduction
        epoch = UTCTime (fromGregorian 1970 1 1)
        bounded = filters { streamReplay = SinceId first (Just third) }
        resumed = resumeSubscription second bounded
    at (epoch 0.001999) resumed `shouldSatisfy` isLeft
    at (epoch 0.002) resumed `shouldBe` Right (StreamRequest GET url
      (params ++ [("since_id",firstId),("until_id",thirdId)]) (accept ++ [("Last-Event-Id",secondId)]))
    build resumed { streamReplay = SinceId first (Just first) } `shouldSatisfy` isLeft
    build resumed { streamReplay = SinceId third (Just second) } `shouldSatisfy` isRight
    build (resumeSubscription first filters) `shouldBe`
      Right (StreamRequest GET url params (accept ++ [("Last-Event-Id",firstId)]))
    build (resumeSubscription first filters { streamReplay = Since now Nothing })
      `shouldBe` build (resumeSubscription first filters)
    fmap streamQuery (build liveActions { streamReplay = SinceId first Nothing, streamRegion = Just AllRegions })
      `shouldBe` Right [("region","all"),("since_id",firstId)]
  it "commits only successful emissions, including two updates and deletion of one UUID" $ do
    let update = Text.replace "insert" "update" . Text.replace (quoted "us") (quoted "non_us")
        one = update redemptionEvent
        two = Text.replace "2.30" "3.02" (Text.replace firstId secondId one)
        deleted = Text.replace "insert" "delete" (Text.replace firstId thirdId redemptionEvent)
        bytes = encodeUtf8 ("data: " <> one <> "\n\ndata: " <> Text.take 81 two)
        (cut,records) = feedSSE (valid (openActionStream 200 "text/event-stream")) bytes
        apply out event = Right (out ++ [mutation event]) :: Either Text [Mutation]
    finishSSE cut `shouldBe` Left TruncatedSSE
    [record] <- either (fail . show) pure (sequence records)
    [e] <- either (fail . show) pure (decodeActionRecord record)
    let saved = valid (processEvent apply (Nothing,[]) e)
    saved `shouldBe` (Just first,[Update])
    eventRegion e `shouldBe` EventNonUS
    processEvent (\_ _ -> Left ("failed" :: Text)) (Nothing,[]) e
      `shouldBe` (Left "failed" :: Either Text (Maybe EventId,[Mutation]))
    let replayed = valid (decode ("[" <> one <> "," <> two <> "," <> deleted <> "]"))
    map (actionId . eventAction) replayed `shouldBe` replicate 3 (actionId (eventAction e))
    foldM (processEvent apply) saved replayed `shouldBe` Right (Just third,[Update,Update,Delete])

framingSpec :: Spec
framingSpec = describe "Incremental SSE" $ do
  let initial = valid (openActionStream 200 "text/event-stream")
      feed (s,rs) chunk = let (s',more) = feedSSE s chunk in (s',rs ++ more)
      checkChunks chunks = do
        let (s,rs) = foldl feed (initial,[]) chunks
        finishSSE s `shouldBe` Right ()
        retryMilliseconds s `shouldBe` Just "009"
        rs `shouldBe` [Right (SSERecord "change" "previous" ("[\n" <> redemptionEvent <> "\n]")),
                       Right (SSERecord "message" "previous" redemptionEvent)]
        map (fmap decodeActionRecord) rs `shouldBe` replicate 2 (Right (decode redemptionEvent))
      bytes = encodeUtf8 ("\xfeff: hello\r\nid: previous\rretry: 009\n\n: keepalive\n\n"
        <> "event: change\r\ndata:[\rdata: " <> redemptionEvent <> "\r\ndata: ]\n\r\n"
        <> "unknown: skip\nretry: -9\nid: bad\0value\ndata:" <> redemptionEvent <> "\r\r")
  it "handles BOM, CR/LF/CRLF, comments, split UTF-8 and multiple data lines at every split" $ do
    checkChunks (map BS.singleton (BS.unpack bytes))
    forM_ [0..BS.length bytes] $ \i -> checkChunks [BS.take i bytes,BS.empty,BS.drop i bytes]
  it "keeps one optional space, empty data and empty IDs distinct from no dispatch" $ do
    let (s,records) = feedSSE initial "id: x\n\ndata:  a:b\ndata\n\nid\n\nevent: test\n\ndata:\n\n:hi\n"
    records `shouldBe` [Right (SSERecord "message" "x" " a:b\n"),Right (SSERecord "message" "" "")]
    finishSSE s `shouldBe` Right ()
  it "reports invalid UTF-8 without losing a preceding complete record" $ do
    let (s,records) = feedSSE initial ("data: []\n\ndata: " <> BS.pack [0xc3,0x28] <> "\n\n")
    records `shouldBe` [Right (SSERecord "message" "" "[]"),Left InvalidUTF8]
    finishSSE s `shouldBe` Right ()
  it "accepts a completed event type without pending data at EOF" $
    forM_ ["event: footer\n", "event: footer\r", "event: footer\r\n"] $ \chunk -> do
      let (s,records) = feedSSE initial chunk
      records `shouldBe` []
      finishSSE s `shouldBe` Right ()
  it "rejects interrupted messages instead of dispatching them at EOF" $
    forM_ ["data: []","data: []\n","data: []\r\n","data: \xc3","event: footer","event: footer\ndata:\n"] $ \chunk -> do
      let (s,records) = feedSSE initial chunk
      records `shouldBe` []
      finishSSE s `shouldBe` Left TruncatedSSE
