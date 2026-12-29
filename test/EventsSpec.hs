{-# LANGUAGE OverloadedStrings #-}

module EventsSpec (spec) where

import Data.Aeson (Value (..), object, (.=))
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString as ByteString
import Data.Either (isLeft)
import Data.Scientific (scientific)
import Data.Text (Text)
import Alpaca.Streaming.Events
import Alpaca.Streaming.MarketData
  ( StreamFeed (..), StreamMessage (..) )
import Test.Hspec

decodeFixture :: StreamFeed -> FilePath -> IO [TypedStreamEvent]
decodeFixture feed path = do
  bytes <- ByteString.readFile path
  case decodeTypedFrame feed bytes of
    Left problem -> expectationFailure problem >> pure []
    Right messages -> pure messages

spec :: Spec
spec = do
  describe "stock streaming typed JSON events" $ do
    it "decodes a 10-element documented-schema-compatible mixed stock batch" $ do
      events <- decodeFixture StockIex "test/fixtures/streaming/typed-stock.json"
      length events `shouldBe` 10
      case events of
        (MarketDataEvent (StockTradeEvent trade) raw : _) -> do
          stockTradeSymbol trade `shouldBe` "ZKLT"
          stockTradeId trade `shouldBe` 73000000000421
          stockTradePrice trade `shouldBe` 31.8870000007
          stockTradeSize trade `shouldBe` 7
          stockTradeExchange trade `shouldBe` Just "J"
          stockTradeConditions trade `shouldBe` Just ["I", "@"]
          stockTradeTape trade `shouldBe` Just "B"
          show (stockTradeTime trade) `shouldBe` "2032-04-06 14:12:35.009876341 UTC"
          case raw of
            Object props ->
              KeyMap.lookup "new_trade_field" props `shouldBe`
                Just (object ["nested" .= True])
            _ -> expectationFailure "typed payload lost its original JSON object"
        _ -> expectationFailure "expected typed stock trade event"

    it "decodes stock quotes with integer round-lot sizes" $ do
      events <- decodeFixture StockSip "test/fixtures/streaming/typed-stock.json"
      case events of
        (_ : MarketDataEvent (StockQuoteEvent quote) _ : _) -> do
          stockQuoteBidPrice quote `shouldBe` 52.48
          stockQuoteAskPrice quote `shouldBe` 52.54
          stockQuoteBidSize quote `shouldBe` 6
          stockQuoteAskSize quote `shouldBe` 23
          stockQuoteConditions quote `shouldBe` Just ["A"]
          stockQuoteBidExchange quote `shouldBe` Just "P"
          stockQuoteAskExchange quote `shouldBe` Just "N"
        _ -> expectationFailure "expected typed stock quote"

    it "distinguishes minute, updated and daily stock bars" $ do
      events <- decodeFixture StockDelayedSip "test/fixtures/streaming/typed-stock.json"
      case drop 2 events of
        (MarketDataEvent (StockBarEvent MinuteBar minute) _
          : MarketDataEvent (StockBarEvent UpdatedBar updated) _
          : MarketDataEvent (StockBarEvent DailyBar daily) _ : _) -> do
          barVolume minute `shouldBe` 14627
          barTradeCount minute `shouldBe` Just 318
          barVwap minute `shouldBe` Just 72.284137
          barVolume updated `shouldBe` 14664
          barSymbol daily `shouldBe` "RZVD"
        _ -> expectationFailure "stock bar subtype was lost"

    it "decodes stock corrections, cancels, status and LULD independently" $ do
      events <- decodeFixture StockBoats "test/fixtures/streaming/typed-stock.json"
      case drop 5 events of
        (MarketDataEvent (StockCorrectionEvent corrected) _
          : MarketDataEvent (StockCancelErrorEvent canceled) _
          : MarketDataEvent (StockStatusEvent status) _
          : MarketDataEvent (StockLuldEvent luld) _ : _) -> do
          correctionOriginalId corrected `shouldBe` 73000000000437
          correctionCorrectedId corrected `shouldBe` 73000000000442
          correctionOriginalPrice corrected `shouldBe` 27.6013
          correctionCorrectedPrice corrected `shouldBe` 27.5981
          correctionOriginalConditions corrected `shouldBe` [" ", "I"]
          cancelAction canceled `shouldBe` "C"
          cancelTradeId canceled `shouldBe` 927
          statusCode status `shouldBe` "H"
          statusReasonCode status `shouldBe` Just "T12"
          luldUpper luld `shouldBe` 29.97
          luldLower luld `shouldBe` 25.43
        _ -> expectationFailure "expected correction/cancel/status/LULD events"

    it "decodes order imbalances separately from trading statuses" $ do
      events <- decodeFixture StockOvernight "test/fixtures/streaming/typed-stock.json"
      case last events of
        MarketDataEvent (StockImbalanceEvent imbalance) (Object props) -> do
          imbalanceSymbol imbalance `shouldBe` "RZVD"
          imbalancePrice imbalance `shouldBe` 72.41
          imbalanceTape imbalance `shouldBe` "B"
          show (imbalanceTime imbalance) `shouldBe` "2032-04-06 19:58:43.834726159 UTC"
          KeyMap.lookup "S" props `shouldBe` Just (String "RZVD")
          KeyMap.lookup "p" props `shouldBe` Just (Number 72.41)
        _ -> expectationFailure "expected typed stock imbalance"

  describe "crypto streaming typed JSON events" $ do
    it "preserves huge trade IDs, fractional size and nanosecond timestamps" $ do
      events <- decodeFixture CryptoUs "test/fixtures/streaming/typed-crypto.json"
      case events of
        (MarketDataEvent (CryptoTradeEvent trade) (Object raw) : _) -> do
          cryptoTradeSymbol trade `shouldBe` "KIP/USD"
          cryptoTradeId trade `shouldBe` 6000000000000010117
          cryptoTradePrice trade `shouldBe` scientific 123456789012345679 (-16)
          cryptoTradeSize trade `shouldBe` 14.703019625
          cryptoTradeTakerSide trade `shouldBe` Just "S"
          show (cryptoTradeTime trade) `shouldBe` "2032-04-06 18:10:26.101357913 UTC"
          KeyMap.lookup "future" raw `shouldBe`
            Just (object ["sequence" .= (42 :: Int)])
        _ -> expectationFailure "expected typed crypto trade"

    it "uses fractional crypto quote sizes and bar volume, not integer lots" $ do
      events <- decodeFixture CryptoEu1 "test/fixtures/streaming/typed-crypto.json"
      case events of
        (_ : MarketDataEvent (CryptoQuoteEvent quote) _
          : MarketDataEvent (CryptoBarEvent MinuteBar bar) _
          : MarketDataEvent (CryptoBarEvent UpdatedBar revised) _
          : MarketDataEvent (CryptoBarEvent DailyBar daily) _ : _) -> do
          cryptoQuoteBidSize quote `shouldBe` 17302.71
          cryptoQuoteAskSize quote `shouldBe` 17036.421
          barVolume bar `shouldBe` 6.024871563
          barTradeCount bar `shouldBe` Just 87
          barVwap bar `shouldBe` Just 17288.3875910241
          barVolume revised `shouldBe` barVolume bar
          barSymbol daily `shouldBe` "TIF/USD"
        _ -> expectationFailure "expected fractional crypto quote and bar payloads"

    it "preserves zero-size deletion levels and true/absent reset flags" $ do
      events <- decodeFixture CryptoUs1 "test/fixtures/streaming/typed-crypto.json"
      case drop 5 events of
        (MarketDataEvent (CryptoOrderbookEvent first) _
          : MarketDataEvent (CryptoOrderbookEvent second) _ : _) -> do
          orderbookReset first `shouldBe` Just True
          case orderbookBids first of
            [bid] -> do
              levelPrice bid `shouldBe` 0.8287
              levelSize bid `shouldBe` 0
              levelDeletes bid `shouldBe` True
            _ -> expectationFailure "expected one bid level"
          case orderbookAsks first of
            [ask] -> do
              levelSize ask `shouldBe` 23.8736
              levelDeletes ask `shouldBe` False
            _ -> expectationFailure "expected one ask level"
          orderbookReset second `shouldBe` Nothing
          orderbookBids second `shouldBe` []
          length (orderbookAsks second) `shouldBe` 1
        _ -> expectationFailure "expected two orderbook events"

    it "keeps future crypto event tags and all their unknown fields" $ do
      events <- decodeFixture CryptoUs "test/fixtures/streaming/typed-crypto.json"
      case last events of
        UnknownMarketEvent "futureType" (Object props) ->
          KeyMap.lookup "contents" props `shouldBe`
            Just (object ["nested" .= ([1,2,3] :: [Int])])
        _ -> expectationFailure "unknown crypto event was lost"

  describe "compatibility and negative parsing" $ do
    it "keeps control frames alongside typed trades in a heterogeneous batch" $ do
      let bytes = "[{\"T\":\"success\",\"msg\":\"connected\"},"
            <> "{\"T\":\"t\",\"S\":\"BTC/USD\",\"i\":1,\"p\":1.2,"
            <> "\"s\":0.0001,\"t\":\"2026-11-17T10:00:00Z\"},"
            <> "{\"T\":\"error\",\"code\":405,\"msg\":\"limit\"}]"
      case decodeTypedFrame CryptoUs bytes of
        Right [MarketControl (StreamSuccess "connected"),
               MarketDataEvent (CryptoTradeEvent trade) _,
               MarketControl (StreamError 405 "limit")] ->
          cryptoTradeSize trade `shouldBe` 0.0001
        other -> expectationFailure (show other)

    it "does not misinterpret a stock event using crypto field conventions" $ do
      let bytes = "[{\"T\":\"t\",\"S\":\"AAPL\",\"i\":1,\"p\":1.2,"
            <> "\"s\":0.25,\"t\":\"2026-11-17T10:00:00Z\"}]"
      decodeTypedFrame StockIex bytes `shouldSatisfy` isLeft
      decodeTypedFrame CryptoUs bytes `shouldSatisfy` not . isLeft

    it "rejects wrong field types, malformed timestamps and invalid book levels" $ do
      mapM_ (\body -> decodeTypedFrame CryptoUs body `shouldSatisfy` isLeft)
        [ "[{\"T\":\"t\",\"S\":\"BTC/USD\",\"i\":1,\"p\":\"1\",\"s\":1,\"t\":\"2026-11-17T00:00:00Z\"}]"
        , "[{\"T\":\"t\",\"S\":\"BTC/USD\",\"i\":1,\"p\":1,\"s\":1,\"t\":\"not-a-time\"}]"
        , "[{\"T\":\"q\",\"S\":\"BTC/USD\",\"bp\":1,\"bs\":1,\"ap\":2,\"as\":\"3\",\"t\":\"2026-11-17T00:00:00Z\"}]"
        , "[{\"T\":\"o\",\"S\":\"BTC/USD\",\"t\":\"2026-11-17T00:00:00Z\",\"b\":[{\"p\":1}],\"a\":[]}]"
        , "[{\"T\":\"b\",\"S\":\"BTC/USD\",\"o\":1,\"h\":2,\"l\":1,\"c\":1,\"v\":\"4\",\"t\":\"2026-11-17T00:00:00Z\"}]"
        ]
      mapM_ (\body -> decodeTypedFrame StockSip body `shouldSatisfy` isLeft)
        [ "[{\"T\":\"t\",\"S\":\"AAPL\",\"i\":1,\"p\":1,\"s\":1.5,\"t\":\"2026-11-17T00:00:00Z\"}]"
        , "[{\"T\":\"q\",\"S\":\"AAPL\",\"bp\":1,\"bs\":1.1,\"ap\":2,\"as\":3,\"t\":\"2026-11-17T00:00:00Z\"}]"
        , "[{\"T\":\"c\",\"S\":\"AAPL\",\"oi\":1}]"
        ]

    it "rejects non-array/malformed frames and MsgPack-only options" $ do
      decodeTypedFrame CryptoUs "{\"T\":\"t\"}" `shouldSatisfy` isLeft
      decodeTypedFrame CryptoUs "[{" `shouldSatisfy` isLeft
      decodeTypedFrame CryptoUs "[null]" `shouldSatisfy` isLeft
      decodeTypedFrame OptionOpra "[]" `shouldSatisfy` isLeft
      decodeTypedFrame OptionIndicative "[]" `shouldSatisfy` isLeft

    it "rejects an inconsistent envelope tag in the public decoder" $ do
      let raw = object ["T" .= ("q" :: Text), "S" .= ("BTC/USD" :: Text)]
      decodeTypedMessages CryptoUs [StreamData "t" raw]
        `shouldSatisfy` isLeft

    it "accepts already-decoded data and leaves news for its dedicated decoder" $ do
      let raw = object ["T" .= ("n" :: Text), "id" .= (123 :: Int)]
      decodeTypedMessages StreamNews [StreamData "n" raw]
        `shouldBe` Right [UnknownMarketEvent "n" raw]
