{-# LANGUAGE OverloadedStrings #-}

-- An archive-only consumer. No fixture files or credentials are required.
module EventRoutes (eventRoutes) where

import Control.Monad (unless)
import Data.Bifunctor (first)
import qualified Data.ByteString as BS
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time (UTCTime (..), fromGregorian)

import Alpaca.Decimal (decimalText, parseDecimal)
import Alpaca.Endpoint
import Alpaca.MarketData.Common
import Alpaca.MarketData.CorporateActions
import Alpaca.MarketData.EventContracts
import Alpaca.Models (PageToken (..))
import Alpaca.Streaming.CorporateActions
import Basic (expect)

eventRoutes :: Either Text ()
eventRoutes = do
  let symbols = ["Race-A"]
      q = eventHistory Kalshi symbols instant
      trade = "{\"t\":\"2032-05-10T00:00:00Z\",\"x\":\"kalshi\",\"p\":\"0.6400\",\"s\":\"1.5\",\"tks\":\"yes\"}"
      one = Map.singleton "Race-A"
      page key = "{\"" <> key <> "\":{},\"next_page_token\":null}"
  price <- parseDecimal "0.6400"
  size <- parseDecimal "1.5"
  let tick = EventTrade instant Kalshi price size Yes
  expect (eventContractTrades q) ("{\"trades\":{\"Race-A\":[" <> trade <> "]},\"next_page_token\":null}")
    (EventPage (one [tick]) Nothing)
  expect (eventContractBars q Day) (page "bars") (EventPage Map.empty Nothing)
  expect (eventContractQuotes q) (page "quotes") (EventPage Map.empty Nothing)
  expect (eventContractLatestBars Kalshi symbols) "{\"bars\":{}}" (EventLatest Map.empty)
  expect (eventContractLatestTrades Kalshi symbols) ("{\"trades\":{\"Race-A\":" <> trade <> "}}")
    (EventLatest (one tick))
  expect (eventContractLatestQuotes Kalshi symbols) "{\"quotes\":{}}" (EventLatest Map.empty)
  expect (eventContractSnapshots Kalshi symbols) ("{\"snapshots\":{\"Race-A\":{\"latestTrade\":" <> trade <> "}}}")
    (EventLatest (one (EventSnapshot (Just tick) Nothing Nothing Nothing Nothing)))
  expect (Right (listEventContractCategories [Kalshi])) "{\"Race\":[\"Kite\"]}"
    (Categories (Map.singleton "Race" ["Kite"]))
  expect (listEventContractSeries defaultSeries) "{\"series\":[],\"next_page_token\":null}"
    (CatalogPage [] Nothing)
  expect (listEventContractContracts defaultContracts) "{\"contracts\":[],\"next_page_token\":null}"
    (CatalogPage [] Nothing)
  let events = defaultEvents { catalogFilters = EventFilters [] Nothing (Just True) }
  request <- listEventContractEvents events
  case decodeHttpResponse request 200 "{\"events\":[],\"next_page_token\":\"q+/\"}" of
    Right result | Just resumed <- nextCatalogPage result events ->
      unless (resumed == events { catalogToken = Just (PageToken "q+/") }) (Left "Lost discovery filters")
    _ -> Left "Expected another events page"
  actionReplay

instant :: UTCTime
instant = UTCTime (fromGregorian 2032 5 10) 0

actionReplay :: Either Text ()
actionReplay = do
  let fields = "\"id\":\"00000000-0000-4000-8000-000000000022\",\"process_date\":\"2032-05-10\","
            <> "\"symbol\":\"GLD-R\",\"cusip\":\"111222333\",\"rate\":"
      body = "{\"corporate_actions\":{\"redemptions\":[{" <> fields <> "1.08}]},\"next_page_token\":null}"
      wire = "data: [{\"at\":\"2032-05-10T00:00:00Z\",\"event_id\":\"00000000010000000000000006\","
          <> "\"event_type\":\"redemption_corporateaction_event\",\"region\":\"us\",\"action\":\"update\","
          <> "\"ca\":{" <> fields <> "\"1.100\"}}]\r\n\r"
      sub = liveActions { streamTypes = [RedemptionType] }
  identifier <- parseActionId "00000000-0000-4000-8000-000000000022"
  let action = CorporateAction identifier (utctDay instant) Nothing
        (Redemption (Security "GLD-R" (Just "111222333") Nothing) 1.08 Nothing)
  expect (corporateActions defaultActionQuery) body
    (ActionPage (Map.singleton RedemptionType [action]) mempty Nothing)
  s <- openActionStream 200 "text/event-stream"
  let (prefix,suffix) = BS.splitAt 42 wire
      (s1,partial) = feedSSE s prefix
      (s2,completed) = feedSSE s1 suffix
  first (Text.pack . show) (finishSSE s2)
  case partial ++ completed of
    [Right record] -> do
      batch <- decodeActionRecord record
      case batch of
        [event] -> do
          let apply n change = case actionDetails (eventAction change) of
                Redemption _ amount _ | actionId (eventAction change) == identifier
                    && decimalText amount == "1.100" && mutation change == Update -> Right (n + 1)
                _ -> Left "Unexpected corporate action"
          saved <- processEvent apply (Nothing,0 :: Int) event
          repeated <- processEvent apply saved event
          unless (repeated == (Just (eventId event),1)) (Left "Duplicated update")
          request <- subscribeToCorporateActionsEventsSSE MarketProduction instant
            (resumeSubscription (eventId event) sub)
          unless (lookup "Last-Event-Id" (streamHeaders request) == Just "00000000010000000000000006")
            (Left "Missing reconnect header")
        _ -> Left "Expected one action"
    _ -> Left "Expected one SSE record"
