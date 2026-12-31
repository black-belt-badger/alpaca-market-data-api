{-# LANGUAGE OverloadedStrings #-}

module SharedSpec (spec) where

import Data.Aeson (eitherDecodeStrict', encode)
import qualified Data.ByteString.Lazy as LBS
import Data.Either (isLeft)
import qualified Data.Map.Strict as Map
import Test.Hspec

import Alpaca.Decimal
import Alpaca.Endpoint
import Alpaca.MarketData.Common
import Alpaca.MarketData.Stocks
import Alpaca.Models

spec :: Spec
spec = do
  describe "decimals" $ do
    it "rejects invalid syntax and values" $ do
      parseDecimal "1e4" `shouldBe` Left "invalid decimal digits"
      parseDecimal "1." `shouldBe` Left "invalid fractional digits"
      positiveDecimal " 1" `shouldBe` Left "invalid decimal digits"
      positiveDecimal "0" `shouldBe` Left "amount must be positive"
      positiveDecimal "0.000" `shouldBe` Left "amount must be positive"
      positiveDecimal "-2" `shouldBe` Left "amount must be positive"
      mapM_ (\value -> boundedPercentage value `shouldBe`
        Left "percentage must be at most 100 with up to 9 decimals")
        ["100.000000001", "101", "0.0000000001"]
      fmap decimalText (boundedPercentage "99.999999999") `shouldBe` Right "99.999999999"
      mapM_ (\value -> positiveDecimal value `shouldSatisfy` isLeft)
        ["", "-0.1", "1e-8", ".5", "1.", "NaN", "+1"]
    it "preserves small amounts and explicit trailing zeros" $
      mapM_ (\value -> fmap decimalText (positiveDecimal value) `shouldBe` Right value)
        ["0.0000000000000000001", "1", "12.340000", "999999999.0001"]
    it "rejects malformed wire decimal fields" $ do
      mapM_ (\bytes -> (eitherDecodeStrict' bytes :: Either String Decimal) `shouldSatisfy` isLeft)
        [ "\"NaN\"", "17", "0.05", "null", "\"\"", "\"1e4\"", "\"1e-8\""
        , "\" 1\"", "\"1.\"", "\"+1\"", "\"1.2.3\""
        ]
      let decimal = eitherDecodeStrict' "\"-0.0000100\""
      fmap decimalText decimal `shouldBe` Right "-0.0000100"
      fmap encode decimal `shouldBe` Right "\"-0.0000100\""

  describe "read-only GET" $ do
    let query = MarketQuery ["SYN"] Nothing Nothing Nothing Nothing Nothing
        endpoint = Endpoint GET ["v2","stocks","bars"]
          [("symbols","SYN"),("timeframe","1Day")] NoBody (JsonResponse 200)
          :: Endpoint () BarsPage
    it "describes a bodyless request" $ do
      stockBars query Day [] Nothing `shouldBe` Right endpoint
      encodedBody endpoint `shouldBe` Nothing
    it "decodes responses with extra fields" $
      decodeResponse endpoint "{\"bars\":{},\"next_page_token\":null,\"extra\":true}"
        `shouldBe` Right (BarsPage (SymbolPage Map.empty Nothing))
    it "rejects malformed responses" $
      decodeResponse endpoint "{\"bars\":42,\"next_page_token\":null}" `shouldSatisfy` isLeft
    it "rejects conflicting pagination fields in either order" $ do
      let first = "{\"bars\":{},\"next_page_token\":null,\"next_page_token\":\"page\"}"
          second = "{\"bars\":{},\"next_page_token\":\"page\",\"next_page_token\":null}"
      mapM_ (\body -> do
        decodeResponse endpoint body `shouldBe` Left "duplicate JSON object key"
        decodeHttpResponse endpoint 200 body `shouldBe` Left (InvalidJson "duplicate JSON object key"))
        [first, second]
    it "checks HTTP status and content contracts" $ do
      let noContent = endpoint { endpointResponse = EmptyResponse 204 () }
          multi = endpoint { endpointResponse = JsonResponse 207 } :: Endpoint () [Int]
      decodeHttpResponse noContent 204 "" `shouldBe` Right ()
      decodeHttpResponse noContent 200 "" `shouldBe` Left (UnexpectedStatus 200 Nothing)
      mapM_ (\body -> decodeHttpResponse noContent 204 body `shouldBe` Left UnexpectedBody)
        ["null", "{}", " "]
      decodeHttpResponse multi 207 "[200,403]" `shouldBe` Right [200,403]
      decodeHttpResponse multi 500 "{\"code\":50010000,\"message\":\"failed\"}"
        `shouldBe` Left (UnexpectedStatus 500 (Just (ApiError (Just 50010000) "failed")))
      decodeHttpResponse endpoint 401 "{\"code\":40110000,\"message\":\"unauthorized\"}"
        `shouldBe` Left (UnexpectedStatus 401 (Just (ApiError (Just 40110000) "unauthorized")))
      decodeHttpResponse endpoint 403 "{\"message\":\"denied\"}"
        `shouldBe` Left (UnexpectedStatus 403 (Just (ApiError Nothing "denied")))
      mapM_ (\status -> decodeHttpResponse endpoint status "" `shouldBe`
        Left (UnexpectedStatus status Nothing)) [201,204,500]
      mapM_ (\status -> decodeHttpResponse endpoint status "{\"code\":47,\"message\":\"bad input\"}"
        `shouldBe` Left (UnexpectedStatus status (Just (ApiError (Just 47) "bad input"))))
        [400,404]
      mapM_ (\body -> decodeHttpResponse endpoint 200 body `shouldSatisfy` isInvalidJson)
        [ "{broken", "{}", "[]", "null"
        , "{\"bars\":{\"SYN\":[{\"t\":\"invalid\",\"o\":3,\"h\":4,\"l\":2,\"c\":3,\"v\":7,\"n\":4,\"vw\":3}]},\"next_page_token\":null}"
        ]
    it "distinguishes an empty success from JSON with the same status" $ do
      let empty = endpoint { endpointResponse = EmptyResponse 200 () }
      decodeHttpResponse empty 200 "" `shouldBe` Right ()
      decodeHttpResponse endpoint 200 "" `shouldSatisfy` isInvalidJson
      mapM_ (\body -> decodeHttpResponse empty 200 body `shouldBe` Left UnexpectedBody)
        ["{}", "null", "\"text\"", "{\"id\":1}", "\n"]
      mapM_ (\status -> decodeHttpResponse empty status "" `shouldBe`
        Left (UnexpectedStatus status Nothing)) [201,204]
    it "encodes an explicit JSON body without losing false or decimal precision" $ do
      let payload = (False, "-0.0000100" :: String)
          request = endpoint { endpointBody = JsonBody payload }
      fmap LBS.toStrict (encodedBody request) `shouldBe` Just "[false,\"-0.0000100\"]"

isInvalidJson :: Either ResponseError a -> Bool
isInvalidJson (Left (InvalidJson _)) = True
isInvalidJson _ = False
