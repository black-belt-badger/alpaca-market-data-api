{-# LANGUAGE OverloadedStrings #-}

-- | Pure news WebSocket JSON event contracts, independent of transports.
-- Unlike trade events, T=n articles have no single-symbol S field.
--
-- An RFC 3339 offset can move a decoded instant outside UTC years
-- 0000–9999. Successful response decoding need not make a timestamp
-- a valid request bound. Check the result of the request builder.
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
-- Missing or null symbols decode as an empty list. Invalid symbols
-- (empty, wildcard, or containing commas, whitespace or controls) fail.
-- A missing or null summary, author, content or URL becomes 'Nothing'.
-- Unlike REST, this stream accepts arbitrary URL text, empty headlines
-- or sources and integer IDs beyond signed 64-bit range. Apply required
-- application checks before combining articles from the two transports.
data StreamingNews
  = -- | One published story or revision.
    StreamingNews
      { streamingNewsId :: Integer -- ^ Identifier assigned by the provider.
      , streamingNewsHeadline :: Text -- ^ Published headline.
      , streamingNewsSummary :: Maybe Text -- ^ Article summary when available.
      , streamingNewsAuthor :: Maybe Text -- ^ Byline as supplied.
      , streamingNewsCreatedAt :: UTCTime -- ^ Creation time in UTC. RFC 3339, fraction truncated after twelve digits.
      , streamingNewsUpdatedAt :: UTCTime -- ^ Last revision time in UTC. RFC 3339, fraction truncated after twelve digits.
      , streamingNewsContent :: Maybe Text -- ^ Article body when available.
      , streamingNewsUrl :: Maybe Text -- ^ Link supplied by the provider.
      , streamingNewsSymbols :: [Text] -- ^ Symbols associated with this update.
      , streamingNewsSource :: Text -- ^ Publishing source.
      }
  deriving (Eq, Show)

instance FromJSON StreamingNews where
  parseJSON = withObject "StreamingNews" $ \o -> do
    symbols <- o .:? "symbols"
    when (maybe False (any invalidEventSymbol) symbols) $ fail "invalid news symbol"
    StreamingNews <$> o .: "id" <*> o .: "headline"
      <*> o .:? "summary" <*> o .:? "author"
      <*> articleTime "created_at" o <*> articleTime "updated_at" o
      <*> o .:? "content" <*> o .:? "url"
      <*> pure (maybe [] id symbols) <*> o .: "source"

-- | The parsed article retains the original timestamp text and extra
-- fields. Distinct revisions can share an ID and typed update time
-- after truncation. Compare the parsed articles before deduplicating.
data NewsStreamMessage
  = NewsArticleEvent StreamingNews Value -- ^ Typed article and original parsed value.
  | NewsControl StreamMessage -- ^ Session notice on the news connection.
  | UnknownNewsEvent Text Value -- ^ Unrecognized news tag and parsed object.
  deriving (Eq, Show)

-- | A JSON WebSocket frame is an array; malformed known articles reject the
-- complete frame. Revisions remain separate events, even with the same ID.
decodeNewsFrame :: ByteString.ByteString -> Either String [NewsStreamMessage]
decodeNewsFrame bytes = decodeJsonFrame bytes >>= decodeNewsMessages

-- | Decode a batch in order. A non-object payload, inconsistent tag or malformed
-- known article fails the batch. Unknown object tags retain their original value.
-- This entry point trusts the syntax of an already decoded tag. Even
-- an empty matching tag can pass as unknown. Use the frame decoder to
-- validate tag syntax on untrusted bytes.
decodeNewsMessages :: [StreamMessage] -> Either String [NewsStreamMessage]
decodeNewsMessages = traverse decodeOne
  where
    decodeOne (StreamData tag raw@(Object fields))
      | KeyMap.lookup "T" fields /= Just (String tag) = Left "news envelope tag disagrees with JSON T"
      | tag == "n" = NewsArticleEvent <$> parseEither parseJSON raw <*> pure raw
      | otherwise = Right (UnknownNewsEvent tag raw)
    decodeOne (StreamData _ _) = Left "news event must be an object"
    decodeOne control = Right (NewsControl control)
