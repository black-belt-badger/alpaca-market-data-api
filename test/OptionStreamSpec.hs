{-# LANGUAGE OverloadedStrings #-}

module OptionStreamSpec (spec) where

import Data.Aeson (Value (..), object, (.=))
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Lazy as LazyByteString
import Data.Either (isLeft)
import Data.List (sort)
import Data.MessagePack (Object (..), pack, unpack)
import qualified Data.Vector as Vector
import Alpaca.Streaming.MarketData
  ( StreamFeed (..), StreamEncoding (..), StreamChannel (..)
  , SubscriptionAction (..), StreamMessage (..), streamEncoding
  )
import Alpaca.Streaming.Options
import Test.Hspec

decodeFixture :: IO [OptionMessage]
decodeFixture = do
  content <- ByteString.readFile "test/fixtures/streaming/option-events.msgpack"
  case decodeOptionFrame OptionOpra content of
    Left errorMessage -> expectationFailure errorMessage >> pure []
    Right values -> pure values

packStrict :: Object -> ByteString.ByteString
packStrict = LazyByteString.toStrict . pack

spec :: Spec
spec = do
  describe "pure MsgPack option stream frame decoder" $ do
    it "decodes a real binary fixture containing control, trade, quote and unknown tag" $ do
      messages <- decodeFixture
      length messages `shouldBe` 4
      case messages of
        [ OptionControl (StreamSuccess "connected")
          , OptionTradeEvent trade rawTrade
          , OptionQuoteEvent quote rawQuote
          , OptionUnknown "future" rawUnknown
          ] -> do
          optionTradeSymbol trade `shouldBe` "ZKLT320416C00035000"
          optionTradePrice trade `shouldBe` 1.39
          optionTradeSize trade `shouldBe` 8
          optionTradeExchange trade `shouldBe` "P"
          optionTradeCondition trade `shouldBe` "I"
          show (optionTradeTime trade) `shouldBe` "2032-04-06 14:15:40.31507942 UTC"
          optionQuoteSymbol quote `shouldBe` "RZVD320416P00070000"
          optionQuoteBidPrice quote `shouldBe` 4.23
          optionQuoteAskPrice quote `shouldBe` 4.49
          optionQuoteBidSize quote `shouldBe` 66
          optionQuoteAskSize quote `shouldBe` 21
          optionQuoteBidExchange quote `shouldBe` "Q"
          optionQuoteAskExchange quote `shouldBe` "N"
          optionQuoteCondition quote `shouldBe` "B"
          show (optionQuoteTime quote) `shouldBe` "2032-04-06 14:15:42.839001237 UTC"
          case rawTrade of
            Object props -> KeyMap.lookup "provider_future" props `shouldBe`
              Just (object ["revision" .= (75 :: Int)])
            _ -> expectationFailure "original trade object lost"
          case rawQuote of
            Object props -> KeyMap.member "T" props `shouldBe` True
            _ -> expectationFailure "original quote object lost"
          case rawUnknown of
            Object props -> KeyMap.lookup "v" props `shouldBe`
              Just (object ["visible" .= True])
            _ -> expectationFailure "unknown event dropped"
        other -> expectationFailure ("unexpected MsgPack event family: " ++ show other)

    it "decodes the same fixture on indicative as on OPRA" $ do
      bytes <- ByteString.readFile "test/fixtures/streaming/option-events.msgpack"
      decodeOptionFrame OptionIndicative bytes `shouldBe` decodeOptionFrame OptionOpra bytes

    it "rejects non-option feeds and malformed, partial or trailing binary frames" $ do
      bytes <- ByteString.readFile "test/fixtures/streaming/option-events.msgpack"
      decodeOptionFrame CryptoUs bytes `shouldSatisfy` isLeft
      decodeOptionFrame OptionOpra ByteString.empty `shouldSatisfy` isLeft
      decodeOptionFrame OptionOpra (ByteString.pack [0xc1]) `shouldSatisfy` isLeft
      decodeOptionFrame OptionOpra (ByteString.take 12 bytes) `shouldSatisfy` isLeft
      decodeOptionFrame OptionOpra (bytes <> ByteString.pack [0x00]) `shouldSatisfy` isLeft
      decodeOptionFrame OptionOpra (packStrict $ ObjectMap Vector.empty)
        `shouldSatisfy` isLeft

    it "rejects duplicated/non-string keys instead of silently overwriting" $ do
      let duplicate = ObjectArray $ Vector.singleton $ ObjectMap $ Vector.fromList
            [ (ObjectStr "T", ObjectStr "t")
            , (ObjectStr "T", ObjectStr "q")
            ]
          wrongKey = ObjectArray $ Vector.singleton $ ObjectMap $ Vector.fromList
            [ (ObjectInt 7, ObjectStr "t") ]
      decodeOptionFrame OptionOpra (packStrict duplicate) `shouldSatisfy` isLeft
      decodeOptionFrame OptionOpra (packStrict wrongKey) `shouldSatisfy` isLeft

    it "rejects unsupported binary/extensions and nonfinite IEEE floats" $ do
      let unsupported = ObjectArray $ Vector.singleton $ ObjectMap $ Vector.fromList
            [ (ObjectStr "T", ObjectStr "t")
            , (ObjectStr "binary", ObjectBin $ ByteString.pack [1,2,3])
            ]
          nanPayload = ObjectArray $ Vector.singleton $ ObjectMap $ Vector.fromList
            [ (ObjectStr "T", ObjectStr "t")
            , (ObjectStr "p", ObjectDouble (0/0))
            ]
      decodeOptionFrame OptionOpra (packStrict unsupported) `shouldSatisfy` isLeft
      decodeOptionFrame OptionOpra (packStrict nanPayload) `shouldSatisfy` isLeft

    it "rejects nonintegral quote sizes and missing required option fields" $ do
      let invalidQuote = ObjectArray $ Vector.singleton $ ObjectMap $ Vector.fromList
            [ (ObjectStr "T", ObjectStr "q")
            , (ObjectStr "S", ObjectStr "ZKLT320416C00035000")
            , (ObjectStr "t", ObjectStr "2032-04-06T14:15:40Z")
            , (ObjectStr "bx", ObjectStr "N")
            , (ObjectStr "bp", ObjectDouble 2.15)
            , (ObjectStr "bs", ObjectDouble 1.5)
            , (ObjectStr "ax", ObjectStr "N")
            , (ObjectStr "ap", ObjectDouble 2.55)
            , (ObjectStr "as", ObjectInt 3)
            , (ObjectStr "c", ObjectStr "S")
            ]
          missingTrade = ObjectArray $ Vector.singleton $ ObjectMap $ Vector.fromList
            [ (ObjectStr "T", ObjectStr "t"), (ObjectStr "S", ObjectStr "AAPL") ]
      decodeOptionFrame OptionOpra (packStrict invalidQuote) `shouldSatisfy` isLeft
      decodeOptionFrame OptionOpra (packStrict missingTrade) `shouldSatisfy` isLeft

    it "accepts an empty MsgPack array as an empty option event batch" $ do
      decodeOptionFrame OptionOpra (packStrict $ ObjectArray Vector.empty)
        `shouldBe` Right []

  describe "binary option request builders" $ do
    it "emits auth directly as MessagePack map, without a JSON frame" $ do
      case optionAuthFrame "fake-id" "fake-secret" of
        Left problem -> expectationFailure (show problem)
        Right bytes -> do
          (unpack (LazyByteString.fromStrict bytes) :: Maybe Object)
            `shouldBe` Just (ObjectMap $ Vector.fromList
              [ (ObjectStr "action", ObjectStr "auth")
              , (ObjectStr "key", ObjectStr "fake-id")
              , (ObjectStr "secret", ObjectStr "fake-secret")
              ])
          ByteString.take 1 bytes `shouldBe` ByteString.pack [0x83]

    it "rejects blank or control-bearing credentials with nonrevealing errors" $ do
      optionAuthFrame "" "secret" `shouldSatisfy` isLeft
      optionAuthFrame " \t " "secret" `shouldSatisfy` isLeft
      optionAuthFrame "key" "bad\nsecret" `shouldSatisfy` isLeft

    it "uses feed-specific subscription validation and emits MsgPack only" $ do
      let contract = "ZKLT320416C00035000"
      case optionSubscriptionFrame OptionOpra Subscribe [(Trades, [contract])] of
        Left problem -> expectationFailure (show problem)
        Right bytes -> do
          case (unpack $ LazyByteString.fromStrict bytes :: Maybe Object) of
            Just (ObjectMap pairs) -> sort (Vector.toList pairs)
              `shouldBe` sort
                [ (ObjectStr "action", ObjectStr "subscribe")
                , (ObjectStr "trades",
                    ObjectArray $ Vector.singleton $ ObjectStr contract)
                ]
            other -> expectationFailure (show other)
          ByteString.take 1 bytes `shouldBe` ByteString.pack [0x82]

    it "requires MsgPack for both option feeds and preserves binary 412/413 controls" $ do
      streamEncoding OptionOpra `shouldBe` MsgPackOnly
      streamEncoding OptionIndicative `shouldBe` MsgPackOnly
      let errorFrame code = packStrict $ ObjectArray $ Vector.singleton $
            ObjectMap $ Vector.fromList
              [ (ObjectStr "T", ObjectStr "error")
              , (ObjectStr "code", ObjectInt code)
              , (ObjectStr "msg", ObjectStr "option error")
              ]
      decodeOptionFrame OptionOpra (errorFrame 412)
        `shouldBe` Right [OptionControl (StreamError 412 "option error")]
      decodeOptionFrame OptionIndicative (errorFrame 413)
        `shouldBe` Right [OptionControl (StreamError 413 "option error")]

    it "rejects options quotes wildcard and unsupported channels before writing" $ do
      optionSubscriptionFrame OptionOpra Subscribe [(Quotes, ["*"])]
        `shouldSatisfy` isLeft
      optionSubscriptionFrame OptionIndicative Subscribe [(Bars, ["FAKE"])]
        `shouldSatisfy` isLeft
      optionSubscriptionFrame StockIex Subscribe [(Trades, ["AAPL"])]
        `shouldSatisfy` isLeft

    it "encodes unsubscription as a binary action" $ do
      case optionSubscriptionFrame OptionIndicative Unsubscribe
        [(Trades, ["ZKLT320416C00035000"])] of
        Left problem -> expectationFailure (show problem)
        Right bytes -> do
          case (unpack $ LazyByteString.fromStrict bytes :: Maybe Object) of
            Just (ObjectMap pairs) ->
              sort (Vector.toList pairs) `shouldBe` sort
                [ (ObjectStr "action", ObjectStr "unsubscribe")
                , (ObjectStr "trades",
                    ObjectArray $ Vector.singleton $ ObjectStr "ZKLT320416C00035000")
                ]
            other -> expectationFailure (show other)
