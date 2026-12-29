{-# LANGUAGE OverloadedStrings #-}

-- | Shared GET construction and wire validation for the REST families.
module Alpaca.MarketData.Internal
  ( get, optional, shown, symbolsValue, tokenValue, cursor, csv, symbolFilter, pagination
  , fromMarketQuery, boundText, window, sortValue, historyParameters
  ) where

import Control.Monad (when)
import Data.Aeson (Object, (.:))
import Data.Aeson.Types (Parser)
import Data.Char (isControl)
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time (UTCTime (..))
import Alpaca.Endpoint (Endpoint (..), Method (GET), RequestBody (NoBody),
                        ResponseSpec (JsonResponse))
import Alpaca.MarketData.Common
import Alpaca.MarketData.Time (dayText, timeText)
import Alpaca.Models (PageToken (..))

get :: [Text] -> [(Text, Text)] -> Endpoint () a
get path params = Endpoint GET path params NoBody (JsonResponse 200)

optional :: Text -> Maybe Text -> [(Text, Text)]
optional key = maybe [] (\value -> [(key,value)])

shown :: Show a => a -> Text
shown = Text.pack . show

csv :: Text -> (a -> Text) -> [a] -> [(Text, Text)]
csv _ _ [] = []
csv key render xs = [(key, Text.intercalate "," (map render xs))]

symbolFilter :: Text -> [Text] -> Either Text [(Text, Text)]
symbolFilter _ [] = Right []
symbolFilter key xs = do
  value <- symbolsValue Nothing xs
  pure [(key, value)]

pagination :: Int -> Maybe Int -> Maybe PageToken -> Either Text [(Text, Text)]
pagination cap limit page = do
  when (maybe False (\n -> n < 1 || n > cap) limit) $
    Left ("limit must be 1.." <> shown cap)
  token <- traverse tokenValue page
  pure $ optional "limit" (shown <$> limit) ++ optional "page_token" token

symbolsValue :: Maybe Int -> [Text] -> Either Text Text
symbolsValue cap symbols = do
  validateMarketQuery cap (MarketQuery symbols Nothing Nothing Nothing Nothing Nothing)
  when (any (Text.any isControl) symbols) $ Left "invalid control character in symbol"
  pure (Text.intercalate "," symbols)

tokenValue :: PageToken -> Either Text Text
tokenValue (PageToken token)
  | Text.null token = Left "page token must not be empty"
  | otherwise = Right token

cursor :: Object -> Parser (Maybe PageToken)
cursor obj = do
  token <- obj .: "next_page_token"
  when (maybe False (Text.null . unPageToken) token) $ fail "empty next_page_token"
  pure token

fromMarketQuery :: MarketQuery -> HistoryQuery
fromMarketQuery q = HistoryQuery (marketSymbols q)
  (AtUTC <$> marketStart q) (AtUTC <$> marketEnd q)
  (marketLimit q) (marketSort q) (marketPageToken q)

boundText :: Bound -> Either Text Text
boundText (DateOnly d) = dayText d
boundText (AtUTC t) = timeText t

window :: HistoryQuery -> Either Text [(Text, Text)]
window q = do
  start <- traverse boundText (historyStart q)
  end <- traverse boundText (historyEnd q)
  case (historyStart q, historyEnd q) of
    (Just a, Just b) | instant a > instant b -> Left "start must not be after end"
    _ -> pure (optional "start" start ++ optional "end" end)
  where
    instant (DateOnly d) = UTCTime d 0
    instant (AtUTC t) = t

sortValue :: Sort -> Text
sortValue Asc = "asc"
sortValue Desc = "desc"

historyParameters :: Maybe Int -> HistoryQuery -> Maybe Timeframe -> Either Text [(Text, Text)]
historyParameters cap q frame = do
  symbols <- symbolsValue cap (historySymbols q)
  bounds <- window q
  when (maybe False (\n -> n < 1 || n > 10000) (historyLimit q)) $
    Left "page size must be 1..10000"
  token <- traverse tokenValue (historyPageToken q)
  interval <- traverse timeframeText frame
  pure $ [("symbols",symbols)] ++ bounds
    ++ optional "limit" (shown <$> historyLimit q)
    ++ optional "sort" (sortValue <$> historySort q)
    ++ optional "page_token" token ++ optional "timeframe" interval
