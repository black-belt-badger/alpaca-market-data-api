{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedStrings #-}

-- An installed application using only public modules and synthetic bytes.
module Main (main) where

import Control.Monad (unless)
import Data.Aeson (eitherDecodeStrict', object, (.=))
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.Either (isLeft)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time (UTCTime (..), fromGregorian, secondsToDiffTime)
import System.Exit (die)

import Basic (basicRoutes)
import EventRoutes (eventRoutes)
import Streams (streams)
import Alpaca.Endpoint
import Alpaca.MarketData.Common
import Alpaca.MarketData.Stocks
import Alpaca.Models (PageToken (..))
import qualified Alpaca.Streaming.Events as Events
import Alpaca.Streaming.MarketData
import Alpaca.Streaming.Session

main :: IO ()
main = case history >> stockRoutes >> basicRoutes >> eventRoutes >> replay >> streams of
  Left problem -> die (Text.unpack problem)
  Right () -> putStrLn "PASS: alpaca-market-data-api offline, 2 IEX pages, authenticated subscription, minute bar, reconnect acknowledged"

check :: Bool -> Text -> Either Text ()
check ok problem = unless ok (Left problem)

atMinute :: Integer -> UTCTime
atMinute minute = UTCTime (fromGregorian 2032 4 6) (secondsToDiffTime ((14 * 60 + minute) * 60))

history :: Either Text ()
history = do
  let original = MarketQuery ["ZKLT"] (Just (atMinute 0)) (Just (atMinute 1))
                   (Just 1) (Just Asc) Nothing
      cursor = "pine+2/="
      page1 = "{\"bars\":{\"ZKLT\":[{\"t\":\"2032-04-06T14:00:00Z\","
           <> "\"o\":30,\"h\":32,\"l\":29,\"c\":31.25,\"v\":125,\"n\":12,\"vw\":30.784}]},"
           <> "\"next_page_token\":\"pine+2/=\"}"
      page2 = "{\"bars\":{\"ZKLT\":[{\"t\":\"2032-04-06T14:01:00Z\","
           <> "\"o\":31.25,\"h\":33,\"l\":31,\"c\":32.5,\"v\":208,\"n\":17,\"vw\":32.125}]},"
           <> "\"next_page_token\":null}"
  firstRequest <- request original []
  BarsPage one <- first (const "Invalid first page") (decodeHttpResponse firstRequest 200 page1)
  check (symbolPageData one == Map.singleton "ZKLT"
    [Bar (atMinute 0) 30 32 29 31.25 125 (Just 12) (Just 30.784)])
    "Unexpected first bar"
  resumed <- maybe (Left "Missing continuation") Right (nextMarketPage one original)
  check (resumed == original { marketPageToken = Just (PageToken cursor) })
    "Changed filters or cursor"
  secondRequest <- request resumed [("page_token", cursor)]
  BarsPage two <- first (const "Invalid second page") (decodeHttpResponse secondRequest 200 page2)
  check (symbolPageData two == Map.singleton "ZKLT"
    [Bar (atMinute 1) 31.25 33 31 32.5 208 (Just 17) (Just 32.125)])
    "Unexpected second bar"
  check (symbolPageToken two == Nothing && nextMarketPage two resumed == Nothing)
    "Expected a terminal second page"

  -- Even a valid page cannot turn an HTTP error into success.
  check (decodeHttpResponse firstRequest 403 page1 == Left (UnexpectedStatus 403 Nothing))
    "Expected HTTP 403"
  case decodeHttpResponse firstRequest 200 "not json" of
    Left (InvalidJson _) -> pure ()
    _ -> Left "Expected a JSON error"
  where
    request query continuation = do
      endpoint <- stockBars query (Minutes 1) [Raw] (Just Iex)
      let params = [("symbols","ZKLT"), ("start","2032-04-06T14:00:00Z"),
                    ("end","2032-04-06T14:01:00Z"), ("limit","1"), ("sort","asc")]
                   ++ continuation ++ [("timeframe","1Min"), ("adjustment","raw"), ("feed","iex")]
      check (endpoint == Endpoint GET ["v2","stocks","bars"] params NoBody (JsonResponse 200))
        "Unexpected history request"
      pure endpoint

-- Exercise all 18 stock operations through the installed public interface.
-- Reuse the expected rows across envelopes, independent of the test suite.
stockRoutes :: Either Text ()
stockRoutes = do
  let symbol = "ZKLT"
      symbols = [symbol, "YQTR"]
      h = defaultStockHistory { stockFeed = Just Iex, stockAsOf = Just NoMapping }
      sip = h { stockFeed = Just Sip, stockEnd = Just (OnDate (fromGregorian 2020 4 6)) }
      options = LatestOptions (Just (Latest Iex)) (Just "USD")
      bar = "{\"t\":\"2032-04-06T14:00:00Z\",\"o\":8,\"h\":9,\"l\":8,\"c\":9,\"v\":42,\"n\":2,\"vw\":8.5}"
      trade = "{\"t\":\"2032-04-06T14:00:00Z\",\"x\":\"V\",\"i\":7,\"p\":8,\"s\":1,\"z\":\"B\",\"c\":[\"@\"]}"
      quote = "{\"t\":\"2032-04-06T14:00:00Z\",\"bx\":\"V\",\"bp\":8,\"bs\":1,\"ax\":\"V\",\"ap\":9,\"as\":2,\"c\":[],\"z\":\"B\"}"
      b = StockBar (atMinute 0) 8 9 8 9 42 2 8.5
      t = StockTrade (atMinute 0) 7 "V" 8 1 ["@"] "B" Nothing Nothing
      q = StockQuote (atMinute 0) "V" 8 1 "V" 9 2 [] "B"
      snap = StockSnapshot Nothing Nothing Nothing Nothing (Just b) Nothing Nothing
      expect built bytes value = do
        endpoint <- built
        check (decodeHttpResponse endpoint 200 bytes == Right value)
          ("Unexpected response for " <> Text.intercalate "/" (endpointPath endpoint))
      pages multi single key = do
        expect multi ("{\"" <> key <> "\":{},\"next_page_token\":null}")
          (StockPage Map.empty Nothing Nothing)
        expect single ("{\"symbol\":\"ZKLT\",\"" <> key <> "\":[],\"next_page_token\":null}")
          (SingleStockPage symbol [] Nothing Nothing)
      latest multi single key bytes row = do
        expect multi ("{\"" <> key <> "s\":{\"ZKLT\":" <> bytes <> "},\"currency\":\"USD\"}")
          (LatestStocks (Map.singleton symbol row) (Just "USD"))
        expect single ("{\"symbol\":\"ZKLT\",\"" <> key <> "\":" <> bytes <> "}")
          (LatestStock symbol row Nothing)
  pages (stockAuctions symbols sip) (stockAuctionSingle symbol sip) "auctions"
  pages (stockBarsWith symbols h Day [Split]) (stockBarSingle symbol h Day [Split]) "bars"
  pages (stockTradesWith symbols h) (stockTradeSingle symbol h) "trades"
  pages (stockQuotesWith symbols h) (stockQuoteSingle symbol h) "quotes"
  latest (stockLatestBars symbols options) (stockLatestBarSingle symbol options) "bar" bar b
  latest (stockLatestTrades symbols options) (stockLatestTradeSingle symbol options) "trade" trade t
  latest (stockLatestQuotes symbols options) (stockLatestQuoteSingle symbol options) "quote" quote q
  expect (stockSnapshots symbols options) ("{\"ZKLT\":{\"minuteBar\":" <> bar <> "}}")
    (StockSnapshots (Map.singleton symbol snap))
  expect (stockSnapshotSingle symbol options) ("{\"symbol\":\"ZKLT\",\"minuteBar\":" <> bar <> "}")
    snap { snapshotSymbol = Just symbol }
  expect (Right (stockMetaConditions TradeTick TapeB)) "{\"@\":\"Print\"}"
    (StockConditions (Map.singleton "@" "Print"))
  expect (Right (stockMetaExchanges (Just (Latest Iex)))) "{\"V\":\"Venue\"}"
    (StockExchanges (Map.singleton "V" "Venue"))

control :: ByteString -> Either Text StreamMessage
control bytes = case decodeJsonFrame bytes of
  Right [message] -> Right message
  _ -> Left "Expected a single control message"

-- A successful decode can still mean rejection or an incomplete snapshot.
connect :: SubscriptionState -> ByteString -> Either Text SubscriptionState
connect desired snapshot = do
  welcome <- control "[{\"T\":\"success\",\"msg\":\"connected\"}]"
  phase <- advanceSession AwaitingWelcome welcome
  check (phase == AwaitingAuthentication) "Missing welcome"
  auth <- mkAuthentication "offline-id" "offline-placeholder"
  let expected = object ["action" .= ("auth" :: Text), "key" .= ("offline-id" :: Text),
                         "secret" .= ("offline-placeholder" :: Text)]
  check (eitherDecodeStrict' (encodeAuthentication auth) == Right expected)
    "Unexpected auth encoding"
  reply <- control "[{\"T\":\"success\",\"msg\":\"authenticated\"}]"
  ready <- advanceSession phase reply
  check (ready == SessionReady) "Authentication failed"

  commands <- pendingSubscriptionMessages desired
  check (commands == [object ["action" .= ("subscribe" :: Text), "bars" .= (["ZKLT"] :: [Text])]])
    "Expected one IEX bars subscription"
  ack <- control snapshot
  case ack of
    StreamSubscription channels ->
      check (Map.lookup "bars" channels == Just ["ZKLT"]) "Expected one acknowledged symbol"
    _ -> Left "Expected a subscription acknowledgement"
  active <- applySubscriptionAcknowledgment ack desired
  remaining <- pendingSubscriptionMessages active
  check (subscriptionsConverged active && null remaining) "Subscription did not converge"
  pure active

iexMinuteBar :: Either Text ()
iexMinuteBar = do
  let frame volume = "[{\"T\":\"b\",\"S\":\"ZKLT\",\"t\":\"2032-04-06T14:02:00Z\","
                  <> "\"o\":32.5,\"h\":34,\"l\":32,\"c\":33.75,\"v\":" <> volume
                  <> ",\"n\":18,\"vw\":33.125}]"
  case Events.decodeTypedFrame StockIex (frame "307") of
    Right [Events.MarketDataEvent (Events.StockBarEvent Events.MinuteBar bar) _] ->
      check (bar == Events.MarketBar "ZKLT" 32.5 34 32 33.75 307 (Just 18) (Just 33.125) (atMinute 2))
        "Unexpected streamed bar"
    _ -> Left "Expected one typed minute bar"

  -- Keep the envelope valid so only the typed payload check can reject it.
  let malformed = frame "\"307\""
  case decodeJsonFrame malformed of
    Right [StreamData "b" _] ->
      check (isLeft (Events.decodeTypedFrame StockIex malformed)) "Accepted string bar volume"
    _ -> Left "Expected a valid bar envelope"

  -- A refusal also decodes successfully. Never treat Right alone as access.
  case Events.decodeTypedFrame StockIex "[{\"T\":\"error\",\"code\":409,\"msg\":\"denied\"}]" of
    Right [Events.MarketControl (StreamError code _)] ->
      check (classifyProtocolError code == InsufficientEntitlement) "Expected an entitlement refusal"
    _ -> Left "Expected a decoded error control"

replay :: Either Text ()
replay = do
  check (streamUrl Production StockIex == Right "wss://stream.data.alpaca.markets/v2/iex")
    "Unexpected IEX stream URL"
  desired <- newSubscriptionState StockIex [(Bars, ["ZKLT"])]
  let confirmation = "[{\"T\":\"subscription\",\"bars\":[\"ZKLT\"],\"trades\":[],\"quotes\":[]}]"
  active <- connect desired confirmation
  iexMinuteBar

  let restarted = resetOnDisconnect active
  check (restarted == desired && not (subscriptionsConverged restarted)) "Stale subscription"
  mapM_ (\bad -> check (isLeft (connect restarted bad)) "Accepted an invalid acknowledgement")
    [ "[]", "[{\"T\":\"error\",\"code\":405,\"msg\":\"test limit\"}]"
    , "[{\"T\":\"subscription\",\"quotes\":[\"ZKLT\"]}]"
    , "[{\"T\":\"subscription\",\"bars\":[]}]"
    , "[{\"T\":\"subscription\",\"bars\":[\"RZVD\"]}]"
    , "[{\"T\":\"subscription\",\"bars\":[\"ZKLT\",\"ZKLT\"]}]"
    , "[{\"T\":\"subscription\",\"bars\":[\"ZKLT\"],\"trades\":[\"ZKLT\"]}]"
    ]
  restored <- connect restarted confirmation
  check (restored == active) "Failed to restore the subscription"
