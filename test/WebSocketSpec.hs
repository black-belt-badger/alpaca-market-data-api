{-# LANGUAGE OverloadedStrings #-}

module WebSocketSpec (spec) where

import Control.Monad (forM_, unless)
import Data.Aeson (Value (..), eitherDecodeStrict', object, (.=))
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KM
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.Either (isLeft, isRight)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import Test.Hspec hiding (pending)

import Alpaca.MarketData.EventContracts (Exchange (..), TakerSide (..))
import Alpaca.Streaming.Events
import Alpaca.Streaming.MarketData
import Alpaca.Streaming.News
import Alpaca.Streaming.Options
import Alpaca.Streaming.Session
import Alpaca.Streaming.WebSocket

right :: Either Text a -> IO a
right = either (fail . Text.unpack) pure

step :: BasicSession -> Frame -> SessionEvent -> IO BasicSession
step state frame event = do
  (next, events) <- right $ receiveFrame 1 frame state
  events `shouldBe` [event]
  pure next

idle :: BasicSession -> Expectation
idle state = do
  result <- right (nextSubscription state)
  case result of
    Nothing -> pure ()
    Just _ -> expectationFailure "unexpected outbound command"

issue :: BasicSession -> IO (BasicSession, Frame)
issue state = right (nextSubscription state) >>= maybe (fail "missing command") pure

jsonCommand :: BasicSession -> ByteString -> IO BasicSession
jsonCommand state expected = do
  (next, JsonFrame bytes) <- issue state
  wanted <- either fail pure (eitherDecodeStrict' expected :: Either String Value)
  eitherDecodeStrict' bytes `shouldBe` Right wanted
  idle next
  pure next

welcome, success :: Frame
welcome = JsonFrame "[{\"T\":\"success\",\"msg\":\"connected\"}]"
success = JsonFrame "[{\"T\":\"success\",\"msg\":\"authenticated\"}]"

login :: BasicSession -> IO BasicSession
login initial = do
  idle initial
  waiting <- step initial welcome Connected
  idle waiting
  (sent, JsonFrame auth) <- right (authenticate 0.5 "dummy" "placeholder" waiting)
  unless (eitherDecodeStrict' auth == Right (object
    ["action" .= ("auth" :: Text), "key" .= ("dummy" :: Text), "secret" .= ("placeholder" :: Text)])) $
    expectationFailure "incorrect authentication"
  idle sent
  step sent success Authenticated

stockPaths, cryptoPaths :: [(StreamFeed, Text)]
stockPaths = [(StockIex,"v2/iex"), (StockDelayedSip,"v2/delayed_sip"), (StockOvernight,"v1beta1/overnight")]
cryptoPaths = [(CryptoUs,"v1beta3/crypto/us"), (CryptoUs1,"v1beta3/crypto/us-1"), (CryptoEu1,"v1beta3/crypto/eu-1")]

stock, crypto, tradesAndQuotes :: [(StreamChannel, Text)]
stock = tradesAndQuotes ++ [(Bars,"bars"), (DailyBars,"dailyBars"), (UpdatedBars,"updatedBars"),
                            (Statuses,"statuses"), (Lulds,"lulds"), (Imbalances,"imbalances")]
crypto = tradesAndQuotes ++ [(Bars,"bars"), (DailyBars,"dailyBars"), (UpdatedBars,"updatedBars"),
                             (Orderbooks,"orderbooks")]
tradesAndQuotes = [(Trades,"trades"), (Quotes,"quotes")]

spec :: Spec
spec = do
  describe "Basic feed and channel matrix" $ do
    let paths = stockPaths ++ cryptoPaths ++ [(OptionIndicative,"v1beta1/indicative"),
                                              (StreamNews,"v1beta1/news"), (StreamKalshi,"v1/event_contracts/kalshi")]
    it "keeps nine production paths separate from test and restricted feeds" $ do
      basicProductionFeeds `shouldMatchList` map fst paths
      forM_ (paths ++ [(StreamTest,"v2/test")]) $ \(feed, path) -> do
        streamUrl Production feed `shouldBe` Right ("wss://stream.data.alpaca.markets/" <> path)
        contentType feed `shouldBe` ("Content-Type", if feed == OptionIndicative
          then "application/msgpack" else "application/json")
      forM_ [StockSip,StockBoats,OptionOpra] $ \feed -> newSession feed [] `shouldSatisfy` isLeft
      streamUrl Sandbox StreamKalshi `shouldSatisfy` isLeft
      newSession StreamTest [(Trades,["ZKLT"])] `shouldSatisfy` isLeft
    forM_ ([(f,stock) | (f,_) <- stockPaths] ++ [(f,crypto) | (f,_) <- cryptoPaths] ++
          [(StreamTest,take 3 stock), (StreamNews,[(News,"news")]),
           (StreamKalshi,tradesAndQuotes), (OptionIndicative,tradesAndQuotes)]) $ \(feed, channels) ->
      it ("builds only explicit subscription keys for " ++ show feed) $ do
        allowedChannels feed `shouldMatchList` map fst channels
        let names = ["FAKEPACA" :: Text]
        forM_ channels $ \(channel,key) -> do
          forM_ [(Subscribe,"subscribe" :: Text), (Unsubscribe,"unsubscribe")] $ \(action,verb) ->
            subscriptionMessage feed action [(channel,names)] `shouldBe`
              Right (object ["action" .= verb, Key.fromText key .= names])
        forM_ [minBound..maxBound] $ \channel ->
          unless (channel `elem` map fst channels) $
            subscriptionMessage feed Subscribe [(channel,names)] `shouldSatisfy` isLeft

    forM_ (map fst stockPaths) $ \feed ->
      it ("matches all stock events and automatic trade effects on " ++ show feed) $ do
        let names = ["ZKLT","YQTR","RZVD","QKPT"]
        ready <- right (newSession feed [(channel,names) | (channel,_) <- stock]) >>= login
        (pending, JsonFrame _) <- issue ready
        let entries = "[\"ZKLT\",\"YQTR\",\"RZVD\",\"QKPT\"]"
            keys = ["trades","quotes","bars","dailyBars","updatedBars","statuses","lulds",
                    "imbalances","corrections","cancelErrors"]
            ack = "[{\"T\":\"subscription\"" <> mconcat [",\"" <> key <> "\":" <> entries | key <- keys] <> "}]"
        active <- step pending (JsonFrame ack) Acknowledged
        bytes <- BS.readFile "test/fixtures/streaming/typed-stock.json"
        (_, events) <- right (receiveFrame 12 (JsonFrame bytes) active)
        length events `shouldBe` 10
        case [p | DataEvent Matched (Market p) _ <- events] of
          [StockTradeEvent _, StockQuoteEvent _, StockBarEvent MinuteBar _, StockBarEvent UpdatedBar _,
           StockBarEvent DailyBar _, StockCorrectionEvent c, StockCancelErrorEvent x, StockStatusEvent _,
           StockLuldEvent _, StockImbalanceEvent i] -> do
             (correctionOriginalId c, correctionCorrectedId c) `shouldBe` (73000000000437,73000000000442)
             (cancelAction x, imbalancePrice i) `shouldBe` ("C",72.41)
          other -> expectationFailure (show other)
        let tradeError = "[{\"T\":\"x\",\"S\":\"ZKLT\",\"i\":8,\"a\":\"E\",\"p\":1,\"s\":2,\"t\":\"2032-04-06T14:00:00Z\"}]"
        (_, [DataEvent Matched (Market (StockCancelErrorEvent event)) _]) <-
          right (receiveFrame 13 (JsonFrame tradeError) active)
        cancelAction event `shouldBe` "E"

    forM_ (map fst cryptoPaths) $ \feed ->
      it ("decodes every crypto channel and rebuilds the book on " ++ show feed) $ do
        batch <- BS.readFile "test/fixtures/streaming/typed-crypto.json"
        case decodeTypedFrame feed batch of
          Right [MarketDataEvent (CryptoTradeEvent t) _, MarketDataEvent (CryptoQuoteEvent q) _,
                 MarketDataEvent (CryptoBarEvent MinuteBar m) _, MarketDataEvent (CryptoBarEvent UpdatedBar _) _,
                 MarketDataEvent (CryptoBarEvent DailyBar _) _, MarketDataEvent (CryptoOrderbookEvent _) _,
                 MarketDataEvent (CryptoOrderbookEvent _) _, UnknownMarketEvent "futureType" _] -> do
            cryptoTradeSize t `shouldBe` 14.703019625
            cryptoQuoteBidSize q `shouldBe` 17302.71
            barVolume m `shouldBe` 6.024871563
          other -> expectationFailure (show other)
        let prefix = "\"S\":\"SKY/USD\",\"t\":\"2032-04-06T14:00:00Z\""
            book fields = "{\"T\":\"o\"," <> prefix <> "," <> fields <> "}"
            bars = "{\"T\":\"b\"," <> prefix <> ",\"o\":1.5,\"h\":1.5,\"l\":1.5,\"c\":1.5,\"n\":0,\"v\":0}"
            frames = [bars, book "\"r\":true,\"a\":[{\"p\":2,\"s\":5}],\"b\":[{\"p\":1,\"s\":2}]",
                      book "\"a\":[{\"p\":2,\"s\":0}],\"b\":[{\"p\":1,\"s\":1.25}]",
                      book "\"r\":true,\"a\":[],\"b\":[]"]
        case decodeTypedFrame feed ("[" <> BS.intercalate "," frames <> "]") of
          Right [MarketDataEvent (CryptoBarEvent MinuteBar m) _, MarketDataEvent (CryptoOrderbookEvent a) _,
                 MarketDataEvent (CryptoOrderbookEvent b) _, MarketDataEvent (CryptoOrderbookEvent c) _] -> do
            (barClose m,barTradeCount m,barVolume m) `shouldBe` (1.5,Just 0,0)
            first <- right (applyOrderbook Nothing a)
            bookAsks first `shouldBe` Map.singleton 2 5
            changed <- right (applyOrderbook (Just first) b)
            bookBids changed `shouldBe` Map.singleton 1 1.25
            bookAsks changed `shouldBe` Map.empty
            reset <- right (applyOrderbook (Just changed) c)
            bookBids reset `shouldBe` Map.empty
            applyOrderbook Nothing b `shouldSatisfy` isLeft
            applyOrderbook (Just first) b { orderbookAsks = [BookLevel 1 (-1)] } `shouldSatisfy` isLeft
            applyOrderbook (Just first) b { orderbookSymbol = "KITE/USD" } `shouldSatisfy` isLeft
          other -> expectationFailure (show other)

    it "keeps all three FAKEPACA channels distinct" $ do
      let common = "\"S\":\"FAKEPACA\",\"t\":\"2032-04-06T14:00:00Z\""
          frame = "[{\"T\":\"t\"," <> common <> ",\"i\":2,\"p\":10,\"s\":6}," <>
                  "{\"T\":\"q\"," <> common <> ",\"bp\":10,\"bs\":2,\"ap\":11,\"as\":3}," <>
                  "{\"T\":\"b\"," <> common <> ",\"o\":9,\"h\":10,\"l\":8,\"c\":10,\"v\":19}]"
      case decodeTypedFrame StreamTest frame of
        Right [MarketDataEvent (StockTradeEvent _) _, MarketDataEvent (StockQuoteEvent _) _,
               MarketDataEvent (StockBarEvent MinuteBar bar) _] -> barSymbol bar `shouldBe` "FAKEPACA"
        other -> expectationFailure (show other)

    it "keeps automatic FAKEPACA trade channels without commanding them" $ do
      start <- right (newSession StreamTest [(Trades,["FAKEPACA"])]) >>= login
      sent <- jsonCommand start "{\"action\":\"subscribe\",\"trades\":[\"FAKEPACA\"]}"
      let snapshot = "[{\"T\":\"subscription\",\"trades\":[\"FAKEPACA\"],"
                  <> "\"corrections\":[\"FAKEPACA\"],\"cancelErrors\":[\"FAKEPACA\"]}]"
      confirmed <- step sent (JsonFrame snapshot) Acknowledged
      idle confirmed
      let common = "\"S\":\"FAKEPACA\",\"t\":\"2032-05-01T10:00:00Z\""
          batch = "[{\"T\":\"c\"," <> common <> ",\"oi\":1,\"ci\":2,\"op\":3,\"cp\":4,"
               <> "\"os\":7,\"cs\":8,\"oc\":[],\"cc\":[]},{\"T\":\"x\"," <> common
               <> ",\"i\":2,\"a\":\"C\",\"s\":8,\"p\":4}]"
      (_, [DataEvent Matched (Market (StockCorrectionEvent c)) _,
           DataEvent Matched (Market (StockCancelErrorEvent x)) _]) <-
        right (receiveFrame 3 (JsonFrame batch) confirmed)
      correctionCorrectedId c `shouldBe` cancelTradeId x

  sessionCases
  contractCases
  binaryCases

sessionCases :: Spec
sessionCases = describe "message authentication and full-state updates" $ do
  let bars = [(Bars,["ZKLT"])]
      open = right (newSession StockIex bars)
      initial = "{\"action\":\"subscribe\",\"bars\":[\"ZKLT\"]}"
      ack = JsonFrame "[{\"T\":\"subscription\",\"bars\":[\"ZKLT\"],\"future\":[]}]"
      active = open >>= login >>= (`jsonCommand` initial) >>= \s -> step s ack Acknowledged
      refusal code = JsonFrame ("[{\"T\":\"error\",\"msg\":\"private\",\"code\":" <> code <> "}]")
      tick = "{\"T\":\"b\",\"S\":\"ZKLT\",\"t\":\"2032-04-06T14:00:00Z\",\"o\":8,\"l\":8,\"h\":9,\"c\":9,\"v\":3}"
      dataFrame = JsonFrame ("[" <> tick <> "]")
  it "checks union budgets at construction and replacement without capping trades" $ do
    let names n = [Text.pack ("K" ++ show i) | i <- [1..n :: Int]]
    forM_ (map fst stockPaths) $ \feed -> do
      full <- right (newSession feed [(Bars,names 30),(Quotes,names 30)])
      setSubscriptions [(Trades,names 30),(Imbalances,["EXTRA"])] full `shouldSatisfy` isLeft
      newSession feed [(Bars,names 31)] `shouldSatisfy` isLeft
      newSession feed [(Bars,["*"])] `shouldSatisfy` isLeft
    full <- right (newSession OptionIndicative [(Trades,names 201),(Quotes,names 200)])
    setSubscriptions [(Quotes,names 201)] full `shouldSatisfy` isLeft
    newSession OptionIndicative [(Quotes,["*"])] `shouldSatisfy` isLeft
    newSession OptionIndicative [(Trades,["*"])] `shouldSatisfy` isRight
    newSession CryptoUs [(Quotes,names 201)] `shouldSatisfy` isRight
    forM_ [["A","A"],["*","B"],["K\NUL"]] $ \bad ->
      subscriptionMessage StreamKalshi Subscribe [(Trades,bad)] `shouldSatisfy` isLeft

  it "requires welcome then one command and a timely singleton reply" $ do
    initialState <- open
    let auth time s = isLeft (authenticate time "a" "b" s) `shouldBe` True
    auth 0 initialState
    forM_ [ack,success,dataFrame,JsonFrame "[]",MessagePackFrame "\x90",
           JsonFrame "[{\"T\":\"success\",\"msg\":\"connected\"},{\"T\":\"success\",\"msg\":\"authenticated\"}]"] $
      \frame -> receiveFrame 1 frame initialState `shouldSatisfy` isLeft
    waiting <- step initialState welcome Connected
    receiveFrame 1 success waiting `shouldSatisfy` isLeft
    auth 10 waiting
    (sent, _) <- right (authenticate 9.999 "a" "b" waiting)
    auth 9.999 sent
    (failed, [SessionFailed AuthenticationTimeout]) <- right (receiveFrame 10 success sent)
    sessionPhase failed `shouldBe` SessionRejected AuthenticationTimeout
    (_, [SessionFailed InsufficientEntitlement]) <- right (receiveFrame 10 (refusal "409") sent)
    idle failed
    receiveFrame 1 success failed `shouldSatisfy` isLeft
    rejected <- step sent (refusal "402") (SessionFailed InvalidCredentials)
    show rejected `shouldNotContain` "private"

  it "rejects duplicate JSON keys before conversion to a map" $ do
    forM_ ["[{\"T\":\"success\",\"\\u0054\":\"error\",\"msg\":\"connected\"}]",
           "[{\"T\":\"subscription\",\"bars\":[\"ZKLT\"],\"bars\":[]}]",
           "[{\"T\":\"new\",\"nested\":{\"n\":1,\"n\":2}}]","[]{}",
           "[{\"T\":\"   \"}]", "[{\"T\":\"\\u0000\"}]"] $
      \bytes -> decodeJsonFrame bytes `shouldSatisfy` isLeft
    decodeJsonFrame " \t[ {\"T\":\"future\"} ]\r\n" `shouldSatisfy` isRight

  it "checks all explicit keys and any reported automatic channels" $ do
    ready <- open >>= login
    receiveFrame 1 ack ready `shouldSatisfy` isLeft
    pending <- jsonCommand ready initial
    forM_ ["\"bars\":[]", "\"bars\":[\"ZKLT\",\"ZKLT\"]", "\"bars\":[\"RZVD\"]",
           "\"bars\":[\"ZKLT\"],\"quotes\":[\"X\"]", "\"bars\":[\"ZKLT\"],\"news\":[\"X\"]",
           "\"bars\":[\"ZKLT\"],\"corrections\":[\"X\"]", "\"bars\":[\"ZKLT\"],\"cancelErrors\":[\"X\"]"] $
      \bad -> receiveFrame 2 (JsonFrame ("[{\"T\":\"subscription\"," <> bad <> "}]")) pending `shouldSatisfy` isLeft
    confirmed <- step pending ack Acknowledged
    converged confirmed `shouldBe` True
    receiveFrame 3 ack confirmed `shouldSatisfy` isLeft
    receiveFrame 3 (JsonFrame ("[" <> tick <> ",{\"T\":\"error\",\"msg\":\"x\",\"code\":409}]")) confirmed
      `shouldSatisfy` isLeft

  it "matches the last snapshot and labels unsolicited data, including before acknowledgement" $ do
    pending <- open >>= login >>= (`jsonCommand` initial)
    (same, [DataEvent Unsolicited _ _]) <- right (receiveFrame 3 dataFrame pending)
    same `shouldBe` pending
    confirmed <- step pending ack Acknowledged
    updating <- right (setSubscriptions [(Bars,["RZVD"])] confirmed)
    sent <- jsonCommand updating "{\"action\":\"unsubscribe\",\"bars\":[\"ZKLT\"]}"
    let batch = "[" <> tick <> ",{\"T\":\"i\",\"S\":\"ZKLT\",\"t\":\"2032-04-06T14:00:00Z\",\"p\":1,\"z\":\"A\"},{\"T\":\"more\"}]"
    (still, [DataEvent Matched _ _,DataEvent Unsolicited _ _,UnknownEvent "more" _]) <-
      right (receiveFrame 4 (JsonFrame batch) sent)
    still `shouldBe` sent
    -- Change intent again before the unsubscribe has been acknowledged.
    changed <- right (setSubscriptions [(Trades,["FINAL"])] still)
    receiveFrame 4 ack changed `shouldSatisfy` isLeft
    emptied <- step changed (JsonFrame "[{\"T\":\"subscription\",\"bars\":[]}]") Acknowledged
    adding <- jsonCommand emptied "{\"action\":\"subscribe\",\"trades\":[\"FINAL\"]}"
    final <- step adding (JsonFrame "[{\"T\":\"subscription\",\"trades\":[\"FINAL\"]}]") Acknowledged
    converged final `shouldBe` True
    idle final

  it "retains earlier active subscriptions and blocks repeats after rejected additions" $ do
    old <- active
    more <- right (setSubscriptions [(Bars,["ZKLT","NEW"])] old)
    adding <- jsonCommand more "{\"action\":\"subscribe\",\"bars\":[\"NEW\"]}"
    forM_ [("405",SymbolLimitExceeded),("410",InvalidSubscriptionAction),("414",InvalidSubscriptionSymbol)] $
      \(code,problem) -> do
        rejected <- step adding (refusal code) (UpdateRejected problem)
        idle rejected
        subscriptions rejected `shouldBe` subscriptions more
        converged rejected `shouldBe` False
        (_, [DataEvent Matched _ _]) <- right (receiveFrame 4 dataFrame rejected)
        reconnected <- login (fst (disconnect rejected))
        acknowledgedSubscriptions (subscriptions reconnected) `shouldBe` Map.empty
        updateRejection reconnected `shouldBe` Just problem
        idle reconnected
        resolved <- right (setSubscriptions bars reconnected)
        updateRejection resolved `shouldBe` Nothing
        restored <- jsonCommand resolved initial >>= \s -> step s ack Acknowledged
        converged restored `shouldBe` True
        fixed <- right (setSubscriptions bars rejected)
        converged fixed `shouldBe` True
    forM_ [("406",ConnectionLimitExceeded),("407",SlowConsumer),("409",InsufficientEntitlement),
           ("499",UnknownProtocolError 499),("500",ProviderInternalError)] $ \(code, problem) -> do
      failed <- step adding (refusal code) (SessionFailed problem)
      sessionPhase failed `shouldBe` SessionRejected problem
      subscriptions failed `shouldBe` subscriptions more
      idle failed

  it "resubscribes to the latest intent only after a fresh authentication and reports a gap" $ do
    switching <- active >>= right . setSubscriptions [(Bars,["RZVD"])]
    removing <- jsonCommand switching "{\"action\":\"unsubscribe\",\"bars\":[\"ZKLT\"]}"
    let (fresh,gap) = disconnect removing
    gap `shouldBe` PossibleGap
    acknowledgedSubscriptions (subscriptions fresh) `shouldBe` Map.empty
    sending <- login fresh >>= (`jsonCommand` "{\"action\":\"subscribe\",\"bars\":[\"RZVD\"]}")
    converged sending `shouldBe` False
    receiveFrame 2 ack sending `shouldSatisfy` isLeft
    restored <- step sending (JsonFrame "[{\"T\":\"subscription\",\"bars\":[\"RZVD\"]}]") Acknowledged
    converged restored `shouldBe` True

contractCases :: Spec
contractCases = describe "feed-specific wire values" $ do
  it "preserves paired contract levels, absent sides, YES prices and case-sensitive identity" $ do
    bytes <- BS.readFile "test/fixtures/streaming/kalshi.json"
    ready <- right (newSession StreamKalshi [(Trades,["Fly-2.A"]),(Quotes,["Fly-2.A"])]) >>= login
    sent <- jsonCommand ready "{\"action\":\"subscribe\",\"quotes\":[\"Fly-2.A\"],\"trades\":[\"Fly-2.A\"]}"
    active <- step sent (JsonFrame "[{\"T\":\"subscription\",\"quotes\":[\"Fly-2.A\"],\"trades\":[\"Fly-2.A\"]}]") Acknowledged
    (_, events) <- right (receiveFrame 2 (JsonFrame bytes) active)
    case events of
      [ DataEvent Matched (Market (KalshiQuoteEvent absent)) _
        ,DataEvent Matched (Market (KalshiTradeEvent t)) (Object raw)
        ,DataEvent Unsolicited (Market (KalshiTradeEvent other)) _
        ,DataEvent Matched (Market (KalshiQuoteEvent q)) _
        ,UnknownEvent "future" _ ] -> do
          let levels row = [kalshiYesBid row,kalshiYesAsk row,kalshiNoBid row,kalshiNoAsk row]
          levels absent `shouldBe` [OutcomeLevel 0 0,OutcomeLevel 0.735 2.625,OutcomeLevel 0.265 2.625,OutcomeLevel 0 0]
          levels q `shouldBe` [OutcomeLevel 0.715 3.125,OutcomeLevel 0.755 5.5,OutcomeLevel 0.245 5.5,OutcomeLevel 0.285 3.125]
          kalshiQuoteSymbol q `shouldBe` "Fly-2.A"
          kalshiQuoteExchange q `shouldBe` Kalshi
          kalshiTradeExchange t `shouldBe` Kalshi
          kalshiTradeSize t `shouldBe` 0.625
          kalshiYesPrice t `shouldBe` 0.735000000000000001
          kalshiTakerSide t `shouldBe` No
          kalshiTakerSide other `shouldBe` Yes
          show (kalshiTradeTime t) `shouldBe` "2032-04-06 14:00:00.001002004 UTC"
          KM.lookup "extra" raw `shouldBe` Just (Number 42)
      _ -> expectationFailure (show events)
  it "rejects REST strings, missing pairs, invalid exchanges and malformed known data within a batch" $ do
    let row fields = "[{\"T\":\"future\"},{\"S\":\"A\",\"t\":\"2032-04-06T14:00:00Z\"," <> fields <> "}]"
        trade = "\"T\":\"t\",\"x\":\"kalshi\",\"s\":1,\"tks\":\"yes\",\"p\":"
        quote = "\"T\":\"q\",\"x\":\"kalshi\",\"ybp\":0,\"ybs\":0,\"yap\":0,\"yas\":0,\"nbp\":0,\"nbs\":0,\"nap\":0"
    forM_ [trade <> "\"0.9\"",trade <> "0",trade <> "1",trade <> "-0.1",
           "\"T\":\"t\",\"x\":\"other\",\"p\":0.3,\"s\":1,\"tks\":\"no\"",
           "\"T\":\"t\",\"x\":\"kalshi\",\"p\":0.3,\"s\":1,\"tks\":\"S\"",
           quote,quote <> ",\"nas\":2",quote <> ",\"nas\":\"0\""] $
      \fields -> decodeTypedFrame StreamKalshi (row fields) `shouldSatisfy` isLeft
    forM_ ["\"T\":\"i\",\"p\":1", "\"T\":\"i\",\"z\":\"A\",\"p\":\"1\"",
           "\"T\":\"x\",\"i\":1,\"a\":\"X\",\"s\":1,\"p\":2",
           "\"T\":\"b\",\"o\":0,\"h\":1,\"l\":0,\"c\":1,\"v\":1.2"] $
      \fields -> decodeTypedFrame StockIex (row fields) `shouldSatisfy` isLeft
    decodeTypedFrame CryptoEu1 (row "\"T\":\"o\",\"b\":[],\"a\":[{\"p\":1,\"s\":-1}]") `shouldSatisfy` isLeft
  it "rejects negative bar values atomically, retaining zero and omitted counts" $ do
    forM_ [StockIex,StockOvernight,CryptoUs,CryptoEu1,StreamTest] $ \feed -> do
      let row fields = "{\"T\":\"b\",\"S\":\"FAKEPACA\",\"t\":\"2032-05-01T10:00:00Z\","
                    <> "\"o\":7,\"h\":8,\"l\":6,\"c\":8,\"v\":3" <> fields <> "}"
          batch fields = "[" <> row "" <> "," <> row fields <> "]"
      decodeTypedFrame feed (batch ",\"n\":0,\"vw\":0") `shouldSatisfy` isRight
      forM_ [",\"n\":-1",",\"vw\":-0.01"] $ \bad ->
        decodeTypedFrame feed (batch bad) `shouldSatisfy` isLeft

  it "checks JSON exponents before tokenization and skips escaped string contents" $ do
    let row price = "[{\"T\":\"i\",\"S\":\"Q\",\"z\":\"A\",\"p\":" <> price <>
                  ",\"t\":\"2032-05-01T10:00:00Z\",\"extra\":\"\\\"1e18446744073709551616\\\\\"}]"
    forM_ ["1e18446744073709551616","1E-18446744073709551616","1e+00010001","1e-10001"] $
      \price -> decodeTypedFrame StockIex (row price) `shouldSatisfy` isLeft
    forM_ ["1e10000","1E-10000","1e+00000000000002"] $
      \price -> decodeTypedFrame StockIex (row price) `shouldSatisfy` isRight

  it "rejects malformed entries even when another news symbol matches" $ do
    let article names = "[{\"T\":\"n\",\"id\":1,\"headline\":\"Kite\",\"source\":\"site\",\"symbols\":"
                     <> names <> ",\"created_at\":\"2032-05-01T10:00:00Z\",\"updated_at\":\"2032-05-01T10:00:00Z\"}]"
    decodeNewsFrame (article "[]") `shouldSatisfy` isRight
    forM_ ["","*","bad\\r\\n","\\u0000","Q,UP"] $ \bad ->
      decodeNewsFrame (article ("[\"Q\",\"" <> bad <> "\"]")) `shouldSatisfy` isLeft

  it "keeps news revisions with the same ID and matches any related symbol" $ do
    ready <- right (newSession StreamNews [(News,["Q"])]) >>= login
    sent <- jsonCommand ready "{\"action\":\"subscribe\",\"news\":[\"Q\"]}"
    active <- step sent (JsonFrame "[{\"T\":\"subscription\",\"news\":[\"Q\"]}]") Acknowledged
    let article time content = "{\"T\":\"n\",\"id\":17,\"headline\":\"Wind\",\"summary\":\"\",\"author\":\"\",\"source\":\"Kite\","
          <> "\"created_at\":\"2032-04-06T14:00:00Z\",\"updated_at\":\"2032-04-06T14:00:" <> time
          <> "Z\",\"symbols\":[\"R\",\"Q\"],\"content\":\"" <> content <> "\"}"
    (_, [DataEvent Matched (Article a) _,DataEvent Matched (Article b) _]) <- right $
      receiveFrame 4 (JsonFrame ("[" <> article "00" "" <> "," <> article "00.000000001" "<p>East</p>" <> "]")) active
    streamingNewsId a `shouldBe` streamingNewsId b
    streamingNewsUpdatedAt a `shouldSatisfy` (< streamingNewsUpdatedAt b)
    streamingNewsContent a `shouldBe` Just ""
    streamingNewsContent b `shouldBe` Just "<p>East</p>"

binaryCases :: Spec
binaryCases = describe "independent indicative MessagePack bytes" $ do
  let symbol = "KITE320416C00020000"
      -- Hand-encoded fixarray/fixmap/fixstr, independent of the command codec.
      greeting = MessagePackFrame "\x91\x82\xa1T\xa7success\xa3msg\xa9\&connected"
      loggedIn = MessagePackFrame "\x91\x82\xa1T\xa7success\xa3msg\xad\&authenticated"
      snapshot = MessagePackFrame ("\x91\x83\xa1T\xacsubscription\xa6trades\x91\xb3" <> symbol <>
                                   "\xa6quotes\x91\xb3" <> symbol)
      binaryLogin fresh = do
        waiting <- step fresh greeting Connected
        (sent, MessagePackFrame auth) <- right (authenticate 0.9 "x" "y" waiting)
        unless (auth == "\x83\xa6\&action\xa4\&auth\xa3key\xa1x\xa6secret\xa1y") $
          expectationFailure "wrong auth map"
        connected <- step sent loggedIn Authenticated
        (pending,MessagePackFrame bytes) <- issue connected
        BS.head bytes `shouldBe` 0x83
        forM_ ["\xa6\&action\xa9subscribe","\xa6trades\x91\xb3" <> symbol,"\xa6quotes\x91\xb3" <> symbol] $
          \field -> bytes `shouldSatisfy` BS.isInfixOf field
        step pending snapshot Acknowledged
  it "replays binary login, snapshots, trades, quotes, removal, failure and reconnection" $ do
    fresh <- right (newSession OptionIndicative [(Trades,["KITE320416C00020000"]),(Quotes,["KITE320416C00020000"])])
    receiveFrame 0 welcome fresh `shouldSatisfy` isLeft
    active <- binaryLogin fresh
    converged active `shouldBe` True
    restored <- binaryLogin (fst (disconnect active))
    restored `shouldBe` active
    batch <- BS.readFile "test/fixtures/streaming/indicative.msgpack"
    (_,events) <- right (receiveFrame 11 (MessagePackFrame batch) restored)
    case events of
      [ DataEvent Matched (OptionTradeData a) _
        ,DataEvent Matched (OptionQuoteData b) (Object raw)
        ,DataEvent Matched (OptionTradeData c) _
        ,UnknownEvent "next" (Object next) ] -> do
          optionTradePrice a `shouldBe` 2.125
          (optionQuoteBidPrice b,optionQuoteAskPrice b) `shouldBe` (1.125,1.375)
          show (optionTradeTime a) `shouldBe` "2038-01-19 03:14:08 UTC"
          show (optionQuoteTime b) `shouldBe` "2106-02-07 06:28:23.987654321 UTC"
          show (optionTradeTime c) `shouldBe` "1969-12-31 23:59:59.123456789 UTC"
          KM.lookup "t" raw `shouldBe` Just (String "2106-02-07T06:28:23.987654321Z")
          KM.lookup "u" next `shouldBe` Just (Number 18446744073709551615)
      _ -> expectationFailure (show events)
    trimmed <- right (setSubscriptions [(Trades,["KITE320416C00020000"])] active)
    (pending,MessagePackFrame remove) <- issue trimmed
    BS.head remove `shouldBe` 0x82
    remove `shouldSatisfy` BS.isInfixOf "\xa6\&action\xabunsubscribe"
    remove `shouldSatisfy` BS.isInfixOf ("\xa6quotes\x91\xb3" <> symbol)
    let refused = MessagePackFrame "\x91\x83\xa1T\xa5\&error\xa4\&code\xcd\x01\x9d\xa3msg\xa1x"
    failed <- step pending refused (UpdateRejected OptionQuoteWildcardNotAllowed)
    idle failed
    Map.lookup Quotes (activeSubscriptions (subscriptions failed)) `shouldBe` Just (Set.singleton "KITE320416C00020000")
    let remaining = MessagePackFrame ("\x91\x83\xa1T\xacsubscription\xa6trades\x91\xb3" <> symbol <> "\xa6quotes\x90")
    confirmed <- step pending remaining Acknowledged
    converged confirmed `shouldBe` True
  it "rejects bad nanos, wrong extension type, location, width, truncation and trailing bytes" $ do
    let prefix = "\x91\x87\xa1T\xa1t\xa1S\xa1K\xa1p\x01\xa1s\x01\xa1x\xa1X\xa1\&c\xa1I\xa1t"
        decode = decodeOptionFrame OptionIndicative
    decode (prefix <> "\xd6\xff\0\0\0\0") `shouldSatisfy` isRight
    forM_ ["\xd6\x01\0\0\0\0", "\xd5\xff\0\0", "\xd6\xff\0\0\0",
           "\xd7\xff\xee\x6b\x28\0\0\0\0\0", "\xc7\x0c\xff\x3b\x9a\xca\0\0\0\0\0\0\0\0\0",
           "\xc7\x0c\xff\0\0\0\0\x7f\xff\xff\xff\xff\xff\xff\xff",
           "\xb9\&0000-01-01T00:00:00+01:00", "\xb9\&9999-12-31T23:59:59-01:00",
           "\xd6\xff\0\0\0\0\0", "\xbf\&2032-04-06T14:10:00.1234567891Z"] $
      \bad -> decode (prefix <> bad) `shouldSatisfy` isLeft
    forM_ ["\x91\x82\xa1T\xa1n\xa1S\xd6\xff\0\0\0\0","\xdd\xff\xff\xff\xff",
           "\x91\xdf\xff\xff\xff\xff","\x91\x81\xa1T\xa1\xff","[]"] $
      \bad -> decode bad `shouldSatisfy` isLeft
