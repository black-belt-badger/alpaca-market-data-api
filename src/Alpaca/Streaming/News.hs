{-# LANGUAGE OverloadedStrings #-}

-- | Pure news WebSocket JSON event contracts, independent of transports.
-- Unlike trade events, T=n articles have no single-symbol S field.
module Alpaca.Streaming.News
  ( StreamingNews (..)
  , NewsStreamMessage (..)
  , decodeNewsFrame
  , decodeNewsMessages
  ) where

import Control.Monad (when)
import Data.Aeson (FromJSON (..), Value (..), withObject, (.:), (.:?))
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Aeson.Types (parseEither)
import qualified Data.ByteString as ByteString
import Data.Text (Text)
import Data.Time (UTCTime)

import Alpaca.Streaming.Fields (invalidEventSymbol)
import Alpaca.MarketData.Time (articleTime)
import Alpaca.Streaming.MarketData
  ( StreamMessage (..), decodeJsonFrame )

-- | Optional text is Nothing for absent/null and Just "" when explicitly empty.
-- Symbol lists are optional because a story need not reference a ticker.
data StreamingNews = StreamingNews
  { streamingNewsId :: Integer
  , streamingNewsHeadline :: Text
  , streamingNewsSummary :: Maybe Text
  , streamingNewsAuthor :: Maybe Text
  , streamingNewsCreatedAt :: UTCTime
  , streamingNewsUpdatedAt :: UTCTime
  , streamingNewsContent :: Maybe Text
  , streamingNewsUrl :: Maybe Text
  , streamingNewsSymbols :: [Text]
  , streamingNewsSource :: Text
  } deriving (Eq, Show)

instance FromJSON StreamingNews where
  parseJSON = withObject "StreamingNews" $ \o -> do
    symbols <- o .:? "symbols"
    when (maybe False (any invalidEventSymbol) symbols) $ fail "invalid news symbol"
    StreamingNews <$> o .: "id" <*> o .: "headline"
      <*> o .:? "summary" <*> o .:? "author"
      <*> articleTime "created_at" o <*> articleTime "updated_at" o
      <*> o .:? "content" <*> o .:? "url"
      <*> pure (maybe [] id symbols) <*> o .: "source"

-- | Original parsed JSON is retained for unknown future article fields.
data NewsStreamMessage
  = NewsArticleEvent StreamingNews Value
  | NewsControl StreamMessage
  | UnknownNewsEvent Text Value
  deriving (Eq, Show)

-- | A JSON WebSocket frame is an array; malformed known articles reject the
-- complete frame. Revisions remain separate events, even with the same ID.
decodeNewsFrame :: ByteString.ByteString -> Either String [NewsStreamMessage]
decodeNewsFrame bytes = decodeJsonFrame bytes >>= decodeNewsMessages

decodeNewsMessages :: [StreamMessage] -> Either String [NewsStreamMessage]
decodeNewsMessages = traverse decodeOne
  where
    decodeOne (StreamData tag raw@(Object fields))
      | KeyMap.lookup "T" fields /= Just (String tag) = Left "news envelope tag disagrees with JSON T"
      | tag == "n" = NewsArticleEvent <$> parseEither parseJSON raw <*> pure raw
      | otherwise = Right (UnknownNewsEvent tag raw)
    decodeOne (StreamData _ _) = Left "news event must be an object"
    decodeOne control = Right (NewsControl control)
