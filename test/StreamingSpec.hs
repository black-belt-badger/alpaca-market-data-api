{-# LANGUAGE OverloadedStrings #-}

module StreamingSpec (spec) where

import Data.Aeson (object, (.=))
import qualified Data.ByteString as BS
import qualified Data.Map.Strict as Map
import Alpaca.Streaming.MarketData
import Test.Hspec

fixture :: String -> IO BS.ByteString
fixture name = BS.readFile ("test/fixtures/streaming/" ++ name ++ ".json")

spec :: Spec
spec = do
  describe "stream URLs and encoding" $ do
    it "uses versioned production and sandbox paths" $ do
      streamUrl Production StockIex `shouldBe`
        Right "wss://stream.data.alpaca.markets/v2/iex"
      streamUrl Sandbox CryptoEu1 `shouldBe`
        Right "wss://stream.data.sandbox.alpaca.markets/v1beta3/crypto/eu-1"
      streamUrl Production OptionOpra `shouldBe`
        Right "wss://stream.data.alpaca.markets/v1beta1/opra"
      streamUrl Production StreamNews `shouldBe`
        Right "wss://stream.data.alpaca.markets/v1beta1/news"
      streamUrl Production StreamTest `shouldBe`
        Right "wss://stream.data.alpaca.markets/v2/test"
      streamUrl Sandbox StreamTest `shouldBe`
        Left "test stream has no documented sandbox URL"
    it "declares option MsgPack-only protocol" $ do
      streamEncoding OptionIndicative `shouldBe` MsgPackOnly
      streamEncoding OptionOpra `shouldBe` MsgPackOnly
      streamEncoding StockSip `shouldBe` JsonOrMsgPack
  describe "subscription commands" $ do
    it "builds valid JSON subscription/unsubscription messages" $ do
      subscriptionMessage StockIex Subscribe
        [(Trades,["ZKLT"]),(Quotes,["RZVD","YQTR"])]
        `shouldBe` Right (object
          ["action" .= ("subscribe" :: String)
          ,"trades" .= (["ZKLT"] :: [String])
          ,"quotes" .= (["RZVD","YQTR"] :: [String])])
      subscriptionMessage StreamNews Unsubscribe [(News,["*"])]
        `shouldBe` Right (object
          ["action" .= ("unsubscribe" :: String)
          ,"news" .= (["*"] :: [String])])
    it "rejects unsupported channels and duplicate or empty subscriptions" $ do
      subscriptionMessage StreamNews Subscribe [(Trades,["AAPL"])]
        `shouldBe` Left "channel is not supported by this feed"
      subscriptionMessage CryptoUs Subscribe [(News,["*"])]
        `shouldBe` Left "channel is not supported by this feed"
      subscriptionMessage OptionOpra Subscribe [(Bars,["AAPL"])]
        `shouldBe` Left "channel is not supported by this feed"
      subscriptionMessage StockSip Subscribe []
        `shouldBe` Left "at least one subscription channel is required"
      subscriptionMessage StockSip Subscribe [(Trades,["AAPL"]),(Trades,["AMD"])]
        `shouldBe` Left "duplicate subscription channel"
      subscriptionMessage StockSip Subscribe [(Trades,[])]
        `shouldBe` Left "subscription symbols must not be empty"
      subscriptionMessage StockSip Subscribe [(Trades,[""])]
        `shouldBe` Left "invalid subscription symbol"
      subscriptionMessage StockSip Subscribe [(Trades,["A APL"])]
        `shouldBe` Left "invalid subscription symbol"
      subscriptionMessage StockSip Subscribe [(Trades,["AAPL,TSLA"])]
        `shouldBe` Left "invalid subscription symbol"
    it "rejects wildcard option quotes but accepts specific contracts" $ do
      subscriptionMessage OptionOpra Subscribe [(Quotes,["*"])]
        `shouldBe` Left "option quote subscriptions cannot use wildcard"
      subscriptionMessage OptionOpra Subscribe [(Quotes,["AAPL240315C00172500"])]
        `shouldSatisfy` isRight
  describe "incoming control/data frames" $ do
    it "parses connection and error frames" $ do
      welcome <- fixture "connected"
      decodeJsonFrame welcome `shouldBe` Right [StreamSuccess "connected"]
      failure <- fixture "error"
      decodeJsonFrame failure `shouldBe`
        Right [StreamError 406 "No free sockets in the test rig"]
    it "parses full subscription acknowledgments, including automatic channels" $ do
      bytes <- fixture "subscription"
      case decodeJsonFrame bytes of
        Right [StreamSubscription channels] -> do
          Map.lookup "trades" channels `shouldBe` Just ["ZKLT"]
          Map.lookup "quotes" channels `shouldBe` Just ["RZVD","YQTR"]
          Map.lookup "bars" channels `shouldBe` Just ["*"]
          Map.lookup "updatedBars" channels `shouldBe` Just []
          Map.lookup "corrections" channels `shouldBe` Just ["ZKLT"]
          Map.lookup "cancelErrors" channels `shouldBe` Just ["ZKLT"]
        other -> expectationFailure (show other)
    it "preserves heterogeneous data messages in one frame" $ do
      bytes <- fixture "market-batch"
      case decodeJsonFrame bytes of
        Right [StreamData firstType _, StreamData secondType _] ->
          (firstType, secondType) `shouldBe` ("q","b")
        other -> expectationFailure (show other)
    it "rejects a bare object, missing message type and malformed control" $ do
      decodeJsonFrame "{\"T\":\"success\",\"msg\":\"connected\"}"
        `shouldSatisfy` isLeft
      decodeJsonFrame "[{\"S\":\"AAPL\"}]"
        `shouldSatisfy` isLeft
      decodeJsonFrame "[{\"T\":\"error\",\"msg\":\"oops\"}]"
        `shouldSatisfy` isLeft
      decodeJsonFrame "[{\"T\":\"subscription\",\"trades\":\"AAPL\"}]"
        `shouldSatisfy` isLeft
      decodeJsonFrame "[{\"T\":\"\"}]"
        `shouldSatisfy` isLeft

isLeft :: Either a b -> Bool
isLeft (Left _) = True
isLeft _ = False

isRight :: Either a b -> Bool
isRight (Right _) = True
isRight _ = False
