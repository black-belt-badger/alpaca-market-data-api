{-# LANGUAGE OverloadedStrings #-}

module SessionSpec (spec) where

import Data.Aeson (Value, eitherDecodeStrict', object, (.=))
import Data.Either (isLeft)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import Alpaca.Streaming.MarketData
  ( StreamChannel (..), StreamFeed (..), StreamMessage (..)
  , decodeJsonFrame
  )
import Alpaca.Streaming.Session
import Test.Hspec

requireRight :: Either Text a -> IO a
requireRight result = case result of
  Left problem -> fail (Text.unpack problem)
  Right value -> pure value

spec :: Spec
spec = do
  describe "pure market-data authentication" $ do
    it "serializes only the explicit authentication wire object" $ do
      credentials <- requireRight (mkAuthentication "fake-id" "fake-secret")
      (eitherDecodeStrict' $ encodeAuthentication credentials :: Either String Value)
        `shouldBe` Right (object
          [ "action" .= ("auth" :: Text)
          , "key" .= ("fake-id" :: Text)
          , "secret" .= ("fake-secret" :: Text)
          ])

    it "rejects absent, empty and control-bearing secrets" $ do
      case mkAuthentication "" "ok" of
        Left reason ->
          reason `shouldBe` "authentication key must be nonblank and contain no controls"
        Right _ -> expectationFailure "blank key accepted"
      case mkAuthentication "ok" " \t " of
        Left reason ->
          reason `shouldBe` "authentication secret must be nonblank and contain no controls"
        Right _ -> expectationFailure "blank secret accepted"
      case mkAuthentication "ok" "fake\nsecret" of
        Left reason ->
          reason `shouldBe` "authentication secret must be nonblank and contain no controls"
        Right _ -> expectationFailure "control-character secret accepted"

    it "follows the documented welcome and authenticated transitions" $ do
      let connected = StreamSuccess "connected"
          authenticated = StreamSuccess "authenticated"
      advanceSession AwaitingWelcome connected
        `shouldBe` Right AwaitingAuthentication
      advanceSession AwaitingAuthentication authenticated
        `shouldBe` Right SessionReady
      advanceSession AwaitingWelcome authenticated
        `shouldSatisfy` isLeft
      advanceSession AwaitingAuthentication connected
        `shouldSatisfy` isLeft

    it "supports connection-bound authentication deadline validation without a clock" $ do
      authenticationDeadline `shouldBe` 10
      authenticationTimedOut 9.99 AwaitingAuthentication `shouldBe` False
      authenticationTimedOut 10 AwaitingAuthentication `shouldBe` True
      authenticationTimedOut 10 AwaitingWelcome `shouldBe` True
      authenticationTimedOut 12 SessionReady `shouldBe` False

    it "does not retain sensitive provider error messages in the auth state" $ do
      let response = advanceSession AwaitingAuthentication
            (StreamError 402 "fake-secret should not leak")
      response `shouldBe` Right (SessionRejected InvalidCredentials)
      show response `shouldBe` "Right (SessionRejected InvalidCredentials)"

    it "decodes and advances through genuine JSON-array control frame shapes" $ do
      case decodeJsonFrame "[{\"T\":\"success\",\"msg\":\"connected\"}]" of
        Right [message] ->
          advanceSession AwaitingWelcome message
            `shouldBe` Right AwaitingAuthentication
        other -> expectationFailure (show other)
      case decodeJsonFrame "[{\"T\":\"success\",\"msg\":\"authenticated\"}]" of
        Right [message] ->
          advanceSession AwaitingAuthentication message
            `shouldBe` Right SessionReady
        other -> expectationFailure (show other)

  describe "provider error classification" $ do
    it "recognizes authentication, entitlement and session-limit failures" $ do
      map classifyProtocolError [400,401,402,403,404,405,406,407,409,410,412,413,500]
        `shouldBe` [ InvalidSyntax, NotAuthenticated, InvalidCredentials
                   , AlreadyAuthenticated, AuthenticationTimeout
                   , SymbolLimitExceeded, ConnectionLimitExceeded
                   , SlowConsumer, InsufficientEntitlement
                   , InvalidSubscriptionAction, MsgPackRequired
                   , OptionQuoteWildcardNotAllowed, ProviderInternalError
                   ]

    it "distinguishes retry-advised, nonretry and unknown errors" $ do
      retryDisposition SlowConsumer `shouldBe` RetryWithBackoff
      retryDisposition ProviderInternalError `shouldBe` RetryWithBackoff
      retryDisposition InvalidCredentials `shouldBe` FixRequestOrEntitlement
      retryDisposition ConnectionLimitExceeded `shouldBe` FixRequestOrEntitlement
      classifyProtocolError 499 `shouldBe` UnknownProtocolError 499
      retryDisposition (UnknownProtocolError 499) `shouldBe` UnknownDisposition

  describe "full-state subscription reconciliation" $ do
    it "builds only required initial subscription commands" $ do
      state <- requireRight $ newSubscriptionState CryptoUs
        [(Trades, ["BTC/USD"]), (Quotes, ["ETH/USD"])]
      subscriptionsConverged state `shouldBe` False
      pendingSubscriptionMessages state `shouldBe`
        Right [object
          ["action" .= ("subscribe" :: Text)
          , "trades" .= (["BTC/USD"] :: [Text])
          , "quotes" .= (["ETH/USD"] :: [Text])]]

    it "uses full replacement acknowledgments and does not unsubscribe auto channels" $ do
      state <- requireRight $ newSubscriptionState StockIex
        [(Trades, ["AAPL"]), (Quotes, ["MSFT"])]
      let ack = StreamSubscription $ Map.fromList
            [ ("trades", ["AAPL"])
            , ("quotes", ["MSFT"])
            , ("corrections", ["AAPL"])
            , ("cancelErrors", ["AAPL"])
            , ("futureChannel", ["AAPL"])
            ]
      active <- requireRight $ applySubscriptionAcknowledgment ack state
      subscriptionsConverged active `shouldBe` True
      pendingSubscriptionMessages active `shouldBe` Right []
      Map.lookup "futureChannel" (acknowledgedSubscriptions active)
        `shouldBe` Just (Set.singleton "AAPL")

    it "unsubscribes stale symbols before subscribing missing symbols" $ do
      state <- requireRight $ newSubscriptionState CryptoUs
        [(Trades, ["BTC/USD"]), (Quotes, ["ETH/USD"])]
      active <- requireRight $ applySubscriptionAcknowledgment
        (StreamSubscription (Map.fromList
          [("trades", ["BTC/USD", "SOL/USD"]), ("quotes", [])])) state
      pendingSubscriptionMessages active `shouldBe`
        Right [ object
          ["action" .= ("unsubscribe" :: Text)
          , "trades" .= (["SOL/USD"] :: [Text])]
        , object
          ["action" .= ("subscribe" :: Text)
          , "quotes" .= (["ETH/USD"] :: [Text])]
        ]

    it "treats a subsequent acknowledgment as a complete snapshot" $ do
      state <- requireRight $ newSubscriptionState CryptoUs [(Trades, ["BTC/USD"])]
      old <- requireRight $ applySubscriptionAcknowledgment
        (StreamSubscription (Map.fromList [("trades", ["BTC/USD"])])) state
      new <- requireRight $ applySubscriptionAcknowledgment
        (StreamSubscription (Map.fromList [("trades", [])])) old
      subscriptionsConverged old `shouldBe` True
      subscriptionsConverged new `shouldBe` False
      pendingSubscriptionMessages new `shouldBe`
        Right [object ["action" .= ("subscribe" :: Text)
                      , "trades" .= (["BTC/USD"] :: [Text])]]

    it "replaces the desired set without altering the last acknowledgment" $ do
      old <- requireRight $ newSubscriptionState CryptoUs [(Trades, ["BTC/USD"])]
      active <- requireRight $ applySubscriptionAcknowledgment
        (StreamSubscription (Map.fromList [("trades", ["BTC/USD"])])) old
      replaced <- requireRight $ setDesiredSubscriptions
        [(Quotes, ["ETH/USD"])] active
      pendingSubscriptionMessages replaced `shouldBe`
        Right [object ["action" .= ("unsubscribe" :: Text)
                      , "trades" .= (["BTC/USD"] :: [Text])]
              ,object ["action" .= ("subscribe" :: Text)
                      , "quotes" .= (["ETH/USD"] :: [Text])]]

    it "supports an empty desired state and unsubscribes all acknowledged commands" $ do
      desired <- requireRight $ newSubscriptionState CryptoUs [(Trades, ["BTC/USD"])]
      active <- requireRight $ applySubscriptionAcknowledgment
        (StreamSubscription (Map.fromList [("trades", ["BTC/USD"])])) desired
      cleared <- requireRight $ setDesiredSubscriptions [] active
      pendingSubscriptionMessages cleared `shouldBe`
        Right [object ["action" .= ("unsubscribe" :: Text)
                      , "trades" .= (["BTC/USD"] :: [Text])]]

    it "preserves desired intent but clears old acknowledgments after disconnect" $ do
      desired <- requireRight $ newSubscriptionState CryptoUs [(Trades, ["BTC/USD"])]
      active <- requireRight $ applySubscriptionAcknowledgment
        (StreamSubscription (Map.fromList [("trades", ["BTC/USD"])])) desired
      let restarted = resetOnDisconnect active
      desiredSubscriptions restarted `shouldBe` desiredSubscriptions desired
      acknowledgedSubscriptions restarted `shouldBe` Map.empty
      pendingSubscriptionMessages restarted `shouldBe`
        pendingSubscriptionMessages desired

    it "resubscribes only the new IEX symbol after disconnect during a switch" $ do
      let snapshot symbol = StreamSubscription (Map.singleton "bars" [symbol])
          subscribe = object ["action" .= ("subscribe" :: Text), "bars" .= (["RZVD"] :: [Text])]
      initial <- requireRight $ newSubscriptionState StockIex [(Bars, ["ZKLT"])]
      active <- requireRight $ applySubscriptionAcknowledgment (snapshot "ZKLT") initial
      switching <- requireRight $ setDesiredSubscriptions [(Bars, ["RZVD"])] active
      pendingSubscriptionMessages switching `shouldBe` Right
        [object ["action" .= ("unsubscribe" :: Text), "bars" .= (["ZKLT"] :: [Text])], subscribe]

      -- The old connection drops before acknowledging the change.
      let restarted = resetOnDisconnect switching
      subscriptionsConverged restarted `shouldBe` False
      pendingSubscriptionMessages restarted `shouldBe` Right [subscribe]
      restored <- requireRight $ applySubscriptionAcknowledgment (snapshot "RZVD") restarted
      subscriptionsConverged restored `shouldBe` True
      pendingSubscriptionMessages restored `shouldBe` Right []

    it "does not overwrite a good acknowledgment on provider error" $ do
      state <- requireRight $ newSubscriptionState CryptoUs [(Trades, ["BTC/USD"])]
      active <- requireRight $ applySubscriptionAcknowledgment
        (StreamSubscription (Map.fromList [("trades", ["BTC/USD"])])) state
      applySubscriptionAcknowledgment (StreamError 405 "symbol limit") active
        `shouldSatisfy` isLeft
      acknowledgedSubscriptions active
        `shouldBe` Map.fromList [("trades", Set.singleton "BTC/USD")]

    it "rejects disallowed channels, duplicate channels and malformed symbols" $ do
      newSubscriptionState CryptoUs [(News, ["*"])] `shouldSatisfy` isLeft
      newSubscriptionState CryptoUs [(Trades, ["BTC/USD"]), (Trades, ["ETH/USD"])]
        `shouldSatisfy` isLeft
      newSubscriptionState CryptoUs [(Trades, ["BTC\n/USD"])]
        `shouldSatisfy` isLeft
      newSubscriptionState CryptoUs [(Trades, ["BTC/USD", "BTC/USD"])]
        `shouldSatisfy` isLeft
      newSubscriptionState OptionOpra [(Quotes, ["*"])]
        `shouldSatisfy` isLeft
