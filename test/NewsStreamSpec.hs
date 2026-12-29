{-# LANGUAGE OverloadedStrings #-}

module NewsStreamSpec (spec) where

import Data.Aeson (Value (..), object, (.=))
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.Map.Strict as Map
import qualified Data.ByteString as ByteString
import Data.Text (Text)
import Alpaca.Streaming.MarketData (StreamMessage (..))
import Alpaca.Streaming.News
import Test.Hspec

spec :: Spec
spec = do
  describe "streaming news articles" $ do
    it "decodes batched articles with meaningful field assertions and unknown event" $ do
      bytes <- ByteString.readFile "test/fixtures/streaming/typed-news.json"
      case decodeNewsFrame bytes of
        Right [NewsArticleEvent full raw, NewsArticleEvent sparse _, UnknownNewsEvent "future-news" _] -> do
          streamingNewsId full `shouldBe` 81000075
          streamingNewsHeadline full `shouldBe` "Kite relay scheduled for May"
          streamingNewsSummary full `shouldBe` Just "Two teams entered"
          streamingNewsAuthor full `shouldBe` Just ""
          streamingNewsCreatedAt full `shouldSatisfy` (< streamingNewsUpdatedAt full)
          streamingNewsContent full `shouldBe` Just "<p>The course crosses the bay.</p>"
          streamingNewsUrl full `shouldBe` Just "https://kites.invalid/relay"
          streamingNewsSymbols full `shouldBe` ["ZKLT", "RZVD"]
          streamingNewsSource full `shouldBe` "paper-kites"
          raw `shouldSatisfy` hasExtension
          streamingNewsId sparse `shouldBe` 81000076
          streamingNewsSummary sparse `shouldBe` Just ""
          streamingNewsAuthor sparse `shouldBe` Just ""
          streamingNewsContent sparse `shouldBe` Just ""
          streamingNewsUrl sparse `shouldBe` Nothing
          streamingNewsSymbols sparse `shouldBe` []
        other -> expectationFailure (show other)

    it "preserves control messages in a mixed decoded batch" $ do
      decodeNewsFrame "[{\"T\":\"success\",\"msg\":\"connected\"},{\"T\":\"subscription\",\"news\":[\"*\"]}]"
        `shouldBe` Right [NewsControl (StreamSuccess "connected"),
                          NewsControl (StreamSubscription (Map.fromList [("news", ["*"])]))]

    it "rejects malformed frames, missing required values and invalid timestamps" $ do
      decodeNewsFrame "{\"T\":\"n\"}" `shouldSatisfy` isLeft
      decodeNewsFrame "[{\"T\":\"n\",\"headline\":\"not enough\"}]" `shouldSatisfy` isLeft
      decodeNewsFrame "[{\"T\":\"n\",\"id\":1,\"headline\":\"x\",\"source\":\"f\",\"created_at\":\"wrong\",\"updated_at\":\"2032-04-06T16:11:31Z\"}]" `shouldSatisfy` isLeft
      decodeNewsFrame "[{\"T\":\"n\",\"id\":1,\"headline\":\"x\",\"source\":\"f\",\"created_at\":\"2032-04-06T16:11:31Z\",\"updated_at\":\"2032-04-06T16:11:31Z\",\"symbols\":\"TSLA\"}]" `shouldSatisfy` isLeft
      decodeNewsFrame "[{\"T\":\"n\",\"id\":1,\"headline\":\"x\",\"source\":\"f\",\"created_at\":\"2032-04-06T16:11:31Z\",\"updated_at\":\"2032-04-06T16:11:31Z\",\"author\":2}]" `shouldSatisfy` isLeft

    it "rejects malformed known events without swallowing them as unknown" $ do
      let bad = StreamData "n" (object ["T" .= ("n" :: Text), "id" .= ("bad" :: Text)])
      decodeNewsMessages [StreamSuccess "connected", bad] `shouldSatisfy` isLeft
      let contradictory = StreamData "n" (object
            ["T" .= ("q" :: Text), "id" .= (1 :: Integer)])
      decodeNewsMessages [contradictory] `shouldSatisfy` isLeft

hasExtension :: Value -> Bool
hasExtension (Object fields) = KeyMap.member "provider_extension" fields
hasExtension _ = False

isLeft :: Either a b -> Bool
isLeft (Left _) = True
isLeft _ = False
