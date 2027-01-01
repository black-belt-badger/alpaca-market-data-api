{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

import Data.Aeson (eitherDecodeStrict', encode)
import qualified Data.Text as Text
import Test.QuickCheck (NonNegative (..), property, (===))
import qualified Data.ByteString.Lazy as LBS
import Test.Hspec
import Alpaca.Models
import qualified SharedSpec
import qualified MarketDataSpec
import qualified BasicSpec
import qualified EventContractsSpec
import qualified CorporateActionsSpec
import qualified StockSpec
import qualified BatchSpec
import qualified StreamingSpec
import qualified SessionSpec
import qualified EventsSpec
import qualified NewsStreamSpec
import qualified OptionStreamSpec
import qualified WebSocketSpec
import Alpaca.Decimal (decimalText, positiveDecimal)

main :: IO ()
main = hspec $ do
  SharedSpec.spec
  MarketDataSpec.spec
  BasicSpec.spec
  EventContractsSpec.spec
  CorporateActionsSpec.spec
  StockSpec.spec
  BatchSpec.spec
  StreamingSpec.spec
  SessionSpec.spec
  EventsSpec.spec
  NewsStreamSpec.spec
  OptionStreamSpec.spec
  WebSocketSpec.spec
  describe "API error" $ do
    it "parses Alpaca error responses" $
      eitherDecodeStrict' "{\"code\":40110000,\"message\":\"unauthorized\"}"
        `shouldBe` Right (ApiError (Just 40110000) "unauthorized")
    it "round-trips API errors" $ do
      let value = ApiError Nothing "failure"
      eitherDecodeStrict' (LBS.toStrict (encode value)) `shouldBe` Right value
  describe "pagination" $
    it "round-trips page tokens" $ do
      let token = PageToken "next-123"
      eitherDecodeStrict' (LBS.toStrict (encode token)) `shouldBe` Right token

  describe "existing wire invariants (generated)" $ do
    it "round-trips arbitrary page tokens through JSON" $
      property $ \(token :: String) ->
        let page = PageToken (Text.pack token)
        in eitherDecodeStrict' (LBS.toStrict (encode page)) === Right page
    it "round-trips API errors with optional codes" $
      property $ \(code :: Maybe Int) (message :: String) ->
        let err = ApiError code (Text.pack message)
        in eitherDecodeStrict' (LBS.toStrict (encode err)) === Right err
    it "preserves valid positive decimal text without rounding" $
      property $ \(NonNegative whole) (NonNegative fractional) ->
        let amount = Text.pack (show (whole `mod` (1000000000 :: Integer) + 1)
                      ++ "." ++ show (fractional `mod` (1000000000 :: Integer)))
        in fmap decimalText (positiveDecimal amount) === Right amount
