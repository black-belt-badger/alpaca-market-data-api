{-# LANGUAGE OverloadedStrings #-}

-- | News v1beta1. Use 'newsArticlesWith' for date-only or timestamp bounds.
-- The two content switches are independent. Treat HTML as untrusted text.
--
-- An RFC 3339 offset can move a decoded instant outside UTC years
-- 0000–9999. Successful response decoding need not make a timestamp
-- a valid request bound. Check the result of the request builder.
module Alpaca.MarketData.News
  ( NewsContent (..), newsArticlesWith
  , NewsQuery (..), newsArticles, nextNewsPage
  , NewsArticle (..), NewsImage (..), NewsPage (..)
  ) where

import Control.Monad (unless, when)
import Data.Aeson (FromJSON (..), Key, Object, Value, withObject, (.:), (.:?))
import Data.Aeson.Types (Parser)
import Data.Char (isAlphaNum, isAscii, isHexDigit)
import Data.Int (Int64)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time (UTCTime)
import Network.URI (isURI)
import Alpaca.Endpoint (Endpoint)
import Alpaca.MarketData.Common
import Alpaca.MarketData.Internal
import Alpaca.MarketData.Time (articleTime)
import Alpaca.Models (PageToken (..))

-- | Set either switch to 'Nothing' to omit it, or send an explicit boolean.
data NewsContent
  = -- | Request article content or filter articles by its availability.
    NewsContent
      { includeContent :: Maybe Bool -- ^ Request available article text.
      , excludeContentless :: Maybe Bool -- ^ Filter out articles without text.
      }
  deriving (Eq, Show)

-- | Search with optional symbols and inclusive bounds. Omit symbols with
-- @[]@. Sorting uses update time. The schema does not identify which
-- article timestamp the service uses for the start and end filters.
-- The limit is 1–50. Omission sends no limit. The provider operation
-- description says the default is ten articles. Pass 'nextNewsToken' to 'nextHistoryPage'
-- and reuse the same content switches to resume.
-- Reject invalid or reversed bounds, an empty cursor, limits outside
-- 1–50, and empty names or symbols containing whitespace, commas or controls.
-- Default order is newest update first. The default window starts at
-- the beginning of the current day and ends now. Without real-time access
-- the end defaults to 15 minutes ago, with the start at least that old.
newsArticlesWith :: HistoryQuery -> NewsContent -> Either Text (Endpoint () NewsPage)
newsArticlesWith q content = do
  when (maybe False (\n -> n < 1 || n > 50) (historyLimit q)) $
    Left "news limit must be 1..50"
  symbols <- case historySymbols q of
    [] -> pure []
    ss -> do
      value <- symbolsValue Nothing ss
      pure [("symbols",value)]
  bounds <- window q
  token <- traverse tokenValue (historyPageToken q)
  pure $ get ["v1beta1","news"] $ bounds ++ symbols
    ++ optional "sort" (sortValue <$> historySort q)
    ++ optional "limit" (shown <$> historyLimit q)
    ++ optional "include_content" (boolText <$> includeContent content)
    ++ optional "exclude_contentless" (boolText <$> excludeContentless content)
    ++ optional "page_token" token
  where
    boolText True = "true"
    boolText False = "false"

-- | Original timestamp-based search. An empty symbol list omits the filter.
data NewsQuery
  = -- | Select articles by inclusive time window and optional symbols.
    NewsQuery
      { newsStart :: Maybe UTCTime -- ^ Lower bound of the requested time range.
      , newsEnd :: Maybe UTCTime -- ^ Upper bound of the requested time range.
      , newsSymbols :: [Text] -- ^ Symbols to match. An empty list omits the filter.
      , newsSort :: Maybe Sort -- ^ Requested result ordering. Omission leaves the default to the service.
      , newsLimit :: Maybe Int -- ^ Maximum results requested per page, subject to the route limit.
      , newsIncludeContent :: Maybe Bool -- ^ Ask for the article body where available.
      , newsExcludeContentless :: Maybe Bool -- ^ Exclude articles without body text.
      , newsPageToken :: Maybe PageToken -- ^ Cursor from the previous news response.
      }
  deriving (Eq, Show)

-- | Build a news search with inclusive UTC bounds and optional filters.
newsArticles :: NewsQuery -> Either Text (Endpoint () NewsPage)
newsArticles q = newsArticlesWith
  (HistoryQuery (newsSymbols q) (AtUTC <$> newsStart q) (AtUTC <$> newsEnd q)
                (newsLimit q) (newsSort q) (newsPageToken q))
  (NewsContent (newsIncludeContent q) (newsExcludeContentless q))

-- | Resume a t'NewsQuery' without changing the filters, even after an empty page.
-- An absent cursor and an empty token both return 'Nothing'. Strict page
-- decoding rejects empty strings. Check separately restored cursors first.
nextNewsPage :: NewsPage -> NewsQuery -> Maybe NewsQuery
nextNewsPage page query =
  case nextNewsToken page of
    Just token | not (Text.null (unPageToken token)) ->
      Just query { newsPageToken = Just token }
    _ -> Nothing

-- | An image URI with size @thumb@, @small@ or @large@.
-- Only @thumb@, @small@ or @large@ and an absolute URI are accepted.
data NewsImage
  = -- | An image variant linked from a story.
    NewsImage
      { newsImageSize :: Text -- ^ Size label for the image variant.
      , newsImageUrl :: Text -- ^ Link supplied by the provider.
      }
  deriving (Eq, Show)
instance FromJSON NewsImage where
  parseJSON = withObject "NewsImage" $ \o -> do
    size <- o .: "size"
    unless (size `elem` ["thumb","small","large"]) $ fail "invalid image size"
    NewsImage size <$> (o .: "url" >>= uri)

-- network-uri 2.6.4 accepts a narrower IPvFuture syntax and allows padded
-- IPv4 octets and zone identifiers within IPv6. Check IP literals against
-- RFC 3986 §3.2.2, including the removal of the zone extension in RFC 9844.
-- After validating IPvFuture use a known IP literal to check its position
-- and the rest of the URI. Always return the original, unmodified text.
uri :: Text -> Parser Text
uri value = do
  let (prefix, rest) = Text.breakOn "[" value
      (literal, suffix) = Text.breakOn "]" (Text.drop 1 rest)
      valid = case Text.uncons literal of
        Just (v, host) | v == 'v' || v == 'V' ->
          validFuture host && isURI (Text.unpack (prefix <> "[::1" <> suffix))
        _ -> not (Text.any (== '%') literal) && validOctets literal && isURI (Text.unpack value)
  unless valid $ fail "invalid news URI"
  pure value
  where
    validFuture host =
      let (version, rest) = Text.span isHexDigit host
      in not (Text.null version) && Text.isPrefixOf "." rest
        && Text.length rest > 1 && Text.all allowed rest
    allowed c = (isAscii c && isAlphaNum c) || c `elem` ("-._~!$&'()*+,;=:" :: String)
    validOctets literal =
      let (_, tailPart) = Text.breakOnEnd ":" literal
          padded octet = Text.isPrefixOf "0" octet && Text.length octet > 1
      in not (Text.isInfixOf "." tailPart && any padded (Text.splitOn "." tailPart))

nonempty :: Object -> Key -> Parser Text
nonempty o key = do
  value <- o .: key
  when (Text.null value) $ fail "expected nonempty text"
  pure value

-- | Article content and images are required, even when empty. 'articleContent'
-- retains its original type and decodes as @Just text@. The optional URL
-- may also be null. IDs are checked as signed 64-bit values. The two
-- timestamps retain the first twelve fractional digits (picoseconds).
-- Headline and source must be nonempty. The article URL, when supplied,
-- and every image URL must be absolute URIs. Duplicate image JSON values
-- fail the whole article. Image sizes are @thumb@, @small@ or @large@.
-- REST requires an array of symbol strings but does not check each
-- name. Validate before subscribing. Even a wildcard can pass here
-- and fail in the news stream decoder.
-- Unlike the stream article event, this record omits the original
-- timestamp text. An ID and typed update time can conflate revisions.
-- Retain the source JSON if finer precision is needed for reconciliation.
data NewsArticle
  = -- | Story with required content and image fields, either of which can be empty.
    NewsArticle
      { articleId :: Integer -- ^ Identifier assigned by the provider.
      , articleHeadline :: Text -- ^ Published headline.
      , articleAuthor :: Text -- ^ Byline as supplied.
      , articleCreatedAt :: UTCTime -- ^ Creation time in UTC.
      , articleUpdatedAt :: UTCTime -- ^ Last revision time in UTC.
      , articleSummary :: Text -- ^ Required summary text.
      , articleContent :: Maybe Text -- ^ The decoder requires text and returns @Just@ even for empty content.
      , articleImages :: [NewsImage] -- ^ Image variants accompanying the story.
      , articleSymbols :: [Text] -- ^ Symbols associated with this article.
      , articleSource :: Text -- ^ Publishing source.
      , articleUrl :: Maybe Text -- ^ Link supplied by the provider.
      }
  deriving (Eq, Show)
-- | Require content and images. Only the URL may be absent or null.
instance FromJSON NewsArticle where
  parseJSON = withObject "NewsArticle" $ \o -> do
    identifier <- o .: "id" :: Parser Int64
    images <- o .: "images" :: Parser [Value]
    when (Set.size (Set.fromList images) /= length images) $ fail "duplicate news image"
    NewsArticle (toInteger identifier) <$> nonempty o "headline"
      <*> o .: "author" <*> articleTime "created_at" o <*> articleTime "updated_at" o
      <*> o .: "summary" <*> (Just <$> o .: "content") <*> traverse parseJSON images
      <*> o .: "symbols" <*> nonempty o "source" <*> (o .:? "url" >>= traverse uri)

-- | Articles in provider order and a required, nullable continuation.
-- The @next_page_token@ key is required. Null ends pagination. A nonempty
-- string continues. An empty string fails decoding.
data NewsPage
  = -- | Article results and their optional continuation.
    NewsPage
      { newsItems :: [NewsArticle] -- ^ Articles in response order.
      , nextNewsToken :: Maybe PageToken -- ^ Cursor for the next page, if any.
      }
  deriving (Eq, Show)
instance FromJSON NewsPage where
  parseJSON = withObject "NewsPage" $ \o ->
    NewsPage <$> o .: "news" <*> cursor o
