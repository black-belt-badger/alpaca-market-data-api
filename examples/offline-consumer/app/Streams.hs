{-# LANGUAGE OverloadedStrings #-}

-- An installed caller. No fixture files, network or internal modules.
module Streams (streams) where

import Control.Monad (unless)
import Data.Aeson (Value, eitherDecodeStrict')
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.Either (isLeft)
import Data.Text (Text)
import Alpaca.MarketData.EventContracts (TakerSide (No))
import Alpaca.Streaming.Events
import Alpaca.Streaming.MarketData
import Alpaca.Streaming.News (streamingNewsContent)
import Alpaca.Streaming.Options (optionTradeTime)
import Alpaca.Streaming.WebSocket

check :: Bool -> Text -> Either Text ()
check ok problem = unless ok (Left problem)

control :: BasicSession -> Frame -> SessionEvent -> Either Text BasicSession
control state frame expected = do
  (next, events) <- receiveFrame 1 frame state
  check (events == [expected]) "Unexpected WebSocket control"
  pure next

subscribe :: BasicSession -> Frame -> Frame -> Frame -> Either Text (BasicSession, Frame)
subscribe start welcome success snapshot = do
  waiting <- control start welcome Connected
  (sent, _) <- authenticate 1 "offline" "placeholder" waiting
  ready <- control sent success Authenticated
  next <- nextSubscription ready
  case next of
    Nothing -> Left "Expected one subscribe command"
    Just (pending, frame) -> do
      confirmed <- control pending snapshot Acknowledged
      check (converged confirmed) "Snapshot did not confirm intent"
      pure (confirmed, frame)

-- Each expected command, snapshot and event is independent of the builder.
replay :: StreamFeed -> StreamChannel -> Text -> ByteString -> ByteString -> ByteString
       -> Either Text Payload
replay feed channel symbol expected snapshot batch = do
  start <- newSession feed [(channel,[symbol])]
  let connect s = subscribe s (JsonFrame "[{\"T\":\"success\",\"msg\":\"connected\"}]")
                    (JsonFrame "[{\"T\":\"success\",\"msg\":\"authenticated\"}]") (JsonFrame snapshot)
  (active, command) <- connect start
  case (command, eitherDecodeStrict' expected :: Either String Value) of
    (JsonFrame bytes, Right value) -> check (eitherDecodeStrict' bytes == Right value) "Wrong command"
    _ -> Left "Expected a JSON subscription"
  let (fresh, gap) = disconnect active
  check (gap == PossibleGap && fresh == start) "Reconnect retained stale state"
  (restored, _) <- connect fresh
  (_, events) <- receiveFrame 20 (JsonFrame batch) restored
  case events of
    [DataEvent Matched payload _] -> Right payload
    _ -> Left "Expected subscribed data"

streams :: Either Text ()
streams = do
  mapM_ imbalance [StockIex,StockDelayedSip,StockOvernight]
  mapM_ book [CryptoUs,CryptoUs1,CryptoEu1]
  test <- replay StreamTest Bars "FAKEPACA"
    "{\"action\":\"subscribe\",\"bars\":[\"FAKEPACA\"]}"
    "[{\"T\":\"subscription\",\"bars\":[\"FAKEPACA\"]}]"
    "[{\"T\":\"b\",\"S\":\"FAKEPACA\",\"t\":\"2032-05-01T10:00:00Z\",\"o\":8,\"l\":8,\"h\":9,\"c\":9,\"v\":6}]"
  case test of
    Market (StockBarEvent MinuteBar row) -> check (barClose row == 9) "Wrong test close"
    _ -> Left "Missing test bar"
  article <- replay StreamNews News "*"
    "{\"action\":\"subscribe\",\"news\":[\"*\"]}"
    "[{\"T\":\"subscription\",\"news\":[\"*\"]}]"
    ("[{\"T\":\"n\",\"id\":88,\"headline\":\"Wind\",\"source\":\"Lab\",\"symbols\":[],"
     <> "\"created_at\":\"2032-05-01T10:00:00Z\",\"updated_at\":\"2032-05-01T10:00:01Z\",\"content\":\"<p>Calm</p>\"}]")
  case article of
    Article row -> check (streamingNewsContent row == Just "<p>Calm</p>") "Wrong article"
    _ -> Left "Missing wildcard article"
  let trade price = "[{\"T\":\"t\",\"S\":\"Wind-A\",\"x\":\"kalshi\",\"t\":\"2032-05-01T10:00:00Z\","
                 <> "\"p\":" <> price <> ",\"s\":4.5,\"tks\":\"no\"}]"
  printEvent <- replay StreamKalshi Trades "Wind-A"
    "{\"action\":\"subscribe\",\"trades\":[\"Wind-A\"]}"
    "[{\"T\":\"subscription\",\"trades\":[\"Wind-A\"]}]" (trade "0.61")
  case printEvent of
    Market (KalshiTradeEvent row) -> check
      (kalshiYesPrice row == 0.61 && kalshiTradeSize row == 4.5 && kalshiTakerSide row == No)
      "Wrong YES price, quantity or taker"
    _ -> Left "Missing contract trade"
  check (isLeft (decodeTypedFrame StreamKalshi (trade "\"0.61\""))) "Accepted REST price on stream"
  binary
  where
    imbalance feed = do
      event <- replay feed Imbalances "WK"
        "{\"action\":\"subscribe\",\"imbalances\":[\"WK\"]}"
        "[{\"T\":\"subscription\",\"imbalances\":[\"WK\"]}]"
        "[{\"T\":\"i\",\"S\":\"WK\",\"p\":8.25,\"z\":\"A\",\"t\":\"2032-05-01T10:01:00Z\"}]"
      case event of
        Market (StockImbalanceEvent row) -> check (imbalancePrice row == 8.25) "Wrong imbalance"
        _ -> Left "Missing imbalance"
    book feed = do
      event <- replay feed Orderbooks "UP/USD"
        "{\"action\":\"subscribe\",\"orderbooks\":[\"UP/USD\"]}"
        "[{\"T\":\"subscription\",\"orderbooks\":[\"UP/USD\"]}]"
        "[{\"T\":\"o\",\"S\":\"UP/USD\",\"r\":true,\"t\":\"2032-05-01T10:00:00Z\",\"a\":[],\"b\":[{\"p\":3,\"s\":1.25}]}]"
      case event of
        Market (CryptoOrderbookEvent row) -> do
          _ <- applyOrderbook Nothing row
          check (orderbookBids row == [BookLevel 3 1.25]) "Wrong bid"
        _ -> Left "Missing book"

binary :: Either Text ()
binary = do
  check (isLeft (newSession OptionIndicative [(Quotes,["*"])])) "Accepted wildcard option quotes"
  start <- newSession OptionIndicative [(Trades,["WIND320416C00020000"])]
  (active, frame) <- subscribe start
    (MessagePackFrame "\x91\x82\xa1T\xa7success\xa3msg\xa9\&connected")
    (MessagePackFrame "\x91\x82\xa1T\xa7success\xa3msg\xad\&authenticated")
    (MessagePackFrame "\x91\x82\xa1T\xacsubscription\xa6trades\x91\xb3WIND320416C00020000")
  case frame of
    MessagePackFrame bytes -> check (BS.isInfixOf "\xa6trades\x91\xb3WIND320416C00020000" bytes) "Wrong binary selection"
    _ -> Left "Expected binary command"
  let trade = "\x91\x87\xa1T\xa1t\xa1S\xb3WIND320416C00020000\xa1p\x01\xa1s\x02\xa1x\xa1X\xa1\&c\xa1I"
           <> "\xa1t\xd7\xff\0\0\0\4\0\0\0\7"
  (_, events) <- receiveFrame 2 (MessagePackFrame trade) active
  case events of
    [DataEvent Matched (OptionTradeData row) _] ->
      check (show (optionTradeTime row) == "1970-01-01 00:00:07.000000001 UTC") "Lost option nanosecond"
    _ -> Left "Missing option trade"
