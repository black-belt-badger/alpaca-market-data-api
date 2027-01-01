{-# LANGUAGE OverloadedStrings #-}

-- A deliberately narrow diagnostic experiment, private to this test.
module BatchSpec (spec) where

import Alpaca.Endpoint
import Alpaca.MarketData.Common (Timeframe (Minutes))
import Alpaca.MarketData.Stocks
import Alpaca.Models (PageToken (..))
import Control.Monad (forM_, guard)
import Data.Aeson (Value (..), fromJSON, Result (..), eitherDecodeStrict')
import qualified Data.Aeson.KeyMap as KeyMap
import Data.ByteString (ByteString)
import qualified Data.ByteString.Char8 as B
import Data.Either (isLeft)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import Data.Time (UTCTime, diffUTCTime)
import qualified Data.Vector as Vector
import Test.Hspec

data Reason = Missing | NullVolume | InvalidVolume deriving (Eq, Show)
data Problem = Problem Text Int Text Reason deriving (Eq, Show)
data Series = Series [(Int,StockBar)] [Problem] deriving (Eq, Show)
data Batch = Batch (Map.Map Text Series) (Maybe PageToken) deriving (Eq, Show)

type Request = Endpoint () (StockPage StockBar)

-- Narrow scope: the first ascending page for KITE and WIND, no currency
-- conversion. The HTTP decoder rejects duplicate object keys before Value.
diagnose :: Request -> Int -> ByteString -> Maybe Batch
diagnose request status bytes = do
  let raw = request {endpointResponse = JsonResponse 200}
  Right (Object obj) <- pure (decodeHttpResponse raw status bytes)
  guard (not (KeyMap.member "currency" obj))
  token <- case KeyMap.lookup "next_page_token" obj of
    Just Null -> Just Nothing
    Just (String t) | t /= "" -> Just (Just (PageToken t))
    _ -> Nothing
  Object groups <- KeyMap.lookup "bars" obj
  series <- Map.traverseWithKey inspect (KeyMap.toMapText groups)
  pure (Batch series token)
  where
    inspect name (Array rows) = do
      guard (name == "KITE" || name == "WIND")
      parsed <- traverse (inspectRow name) (zip [0..] (Vector.toList rows))
      let times = map fst parsed
      guard (and (zipWith (<) times (drop 1 times)))
      pure (Series [pair | (_,Right pair) <- parsed] [err | (_,Left err) <- parsed])
    inspect _ _ = Nothing

inspectRow :: Text -> (Int,Value) -> Maybe (UTCTime,Either Problem (Int,StockBar))
inspectRow name (i,value@(Object fields)) = do
  guard (all (not . flip KeyMap.member fields) ["S","symbol"])
  case fromJSON value of
    Success bar -> pure (stockBarTime bar,Right (i,bar))
    Error _ -> do
      -- A probe checks the remaining fields, including identity. No value
      -- from the probe is emitted as a bar or included in an aggregate.
      Success probe <- pure (fromJSON (Object (KeyMap.insert "v" (Number 0) fields)))
      let reason = case KeyMap.lookup "v" fields of
            Nothing -> Missing
            Just Null -> NullVolume
            _ -> InvalidVolume
      pure (stockBarTime probe,Left (Problem name i "v" reason))
inspectRow _ _ = Nothing

-- For this fixture the caller expects exactly these three one-minute
-- intervals per symbol. Page completeness alone cannot prove coverage.
volume :: Batch -> Maybe Integer
volume (Batch groups Nothing) = do
  guard (Map.keys groups == ["KITE","WIND"])
  let expected = [read ("2032-01-05 15:0" ++ show n ++ ":00 UTC") | n <- [0..2::Int]]
      total (Series rows problems) = do
        guard (null problems && map (stockBarTime . snd) rows == expected)
        pure (sum (map (toInteger . stockBarVolume . snd) rows))
  sum <$> traverse total groups
volume _ = Nothing

row :: ByteString -> ByteString -> ByteString
row minute field =
  "{\"t\":\"2032-01-05T15:0" <> minute <> ":00Z\",\"o\":3,\"h\":4,\"l\":2,\"c\":3,\"n\":1,\"vw\":3" <> field <> "}"

first, zero, lastRow, good, wind :: ByteString
first = row "0" ",\"v\":5"
zero = row "1" ",\"v\":0"
lastRow = row "2" ",\"v\":7"
good = B.intercalate "," [first,zero,lastRow]
wind = B.intercalate "," [first,row "1" ",\"v\":4",lastRow]

page :: ByteString -> ByteString -> ByteString
page kite other = "{\"bars\":{\"KITE\":[" <> kite <> "],\"WIND\":[" <> other <> "]},\"next_page_token\":null}"

spec :: Spec
spec = describe "Multi-symbol bar diagnostics (test only)" $ do
  request <- runIO (either (fail . show) pure (stockBarsWith ["KITE","WIND"] defaultStockHistory (Minutes 1) []))
  let strict = decodeHttpResponse request 200
      inspect = diagnose request 200
      middle x = page (B.intercalate "," [first,x,lastRow]) wind
      complete = page good wind
      rejected bytes = do
        strict bytes `shouldSatisfy` isLeft
        inspect bytes `shouldBe` Nothing
  it "matches strict rows, preserves zero and aggregates only the complete grid" $ do
    Right original <- pure (strict complete)
    Just batch@(Batch groups Nothing) <- pure (inspect complete)
    Map.map (\xs -> Series (zip [0..] xs) []) (pageRows original) `shouldBe` groups
    volume batch `shouldBe` Just 28
  it "keeps neighbours and the unaffected series with a safe original field path" $ do
    Right original <- pure (strict complete)
    [a,_,c] <- pure (pageRows original Map.! "KITE")
    forM_ [("",Missing),(",\"v\":null",NullVolume),(",\"v\":\"private-value\"",InvalidVolume)] $ \(field,reason) -> do
      let bytes = middle (row "1" field)
      strict bytes `shouldSatisfy` isLeft
      Just batch@(Batch groups Nothing) <- pure (inspect bytes)
      Map.lookup "KITE" groups `shouldBe` Just (Series [(0,a),(2,c)] [Problem "KITE" 1 "v" reason])
      Map.lookup "WIND" groups `shouldBe` Just (Series (zip [0..] (pageRows original Map.! "WIND")) [])
      volume batch `shouldBe` Nothing
  it "distinguishes all rejected rows from empty arrays and a missing minute" $ do
    let bad = row "0" ",\"v\":null"
    Just allBad@(Batch groups _) <- pure (inspect (page bad bad))
    forM_ ["KITE","WIND"] $ \s ->
      Map.lookup s groups `shouldBe` Just (Series [] [Problem s 0 "v" NullVolume])
    Just empty@(Batch noRows _) <- pure (inspect (page "" ""))
    Map.elems noRows `shouldBe` replicate 2 (Series [] [])
    Just gap@(Batch sparse _) <- pure (inspect (page (first <> "," <> lastRow) wind))
    Just (Series [(_,a),(_,c)] []) <- pure (Map.lookup "KITE" sparse)
    diffUTCTime (stockBarTime c) (stockBarTime a) `shouldBe` 120
    map volume [allBad,empty,gap] `shouldBe` replicate 3 Nothing
  it "keeps original indices across multiple defects and blocks totals for missing symbols" $ do
    let broken = B.intercalate "," [row "0" "",zero,row "2" ",\"v\":null"]
    Just batch@(Batch groups _) <- pure (inspect (page broken wind))
    Just (Series kept issues) <- pure (Map.lookup "KITE" groups)
    map fst kept `shouldBe` [1]
    issues `shouldBe` [Problem "KITE" 0 "v" Missing, Problem "KITE" 2 "v" NullVolume]
    volume batch `shouldBe` Nothing
    forM_ ["{}", "{\"KITE\":[]}"] $ \groupsJson -> do
      Just sparse <- pure (inspect ("{\"bars\":" <> groupsJson <> ",\"next_page_token\":null}"))
      volume sparse `shouldBe` Nothing
  it "retains valid pagination without certifying a partial result" $ do
    let more = B.take (B.length complete - 5) complete <> "\"next\"}"
    Just batch@(Batch _ token) <- pure (inspect more)
    token `shouldBe` Just (PageToken "next")
    volume batch `shouldBe` Nothing
    forM_ ["{}", "\"\"", "42"] $ \bad -> rejected (B.take (B.length complete - 5) complete <> bad <> "}")
    rejected "{\"bars\":{}}"
  it "rejects broken envelopes, duplicate keys, lost row identity and unsafe repairs" $ do
    forM_ ["{","null","{}","{\"bars\":null,\"next_page_token\":null}",
           "{\"bars\":{\"KITE\":[],\"K\\u0049TE\":[]},\"next_page_token\":null}",
           middle (row "1" ",\"v\":0,\"v\":1"),middle "null",middle "{}",
           middle "{\"t\":null,\"v\":3}",middle "{\"t\":\"2032-01-05T15:01:00Z\",\"v\":null}"] rejected
    forM_ [middle first,page (lastRow <> "," <> first) wind,
           middle (row "1" ",\"v\":1,\"S\":\"WIND\""),
           "{\"bars\":{\"OTHER\":[]},\"next_page_token\":null}"] $ \bytes ->
      inspect bytes `shouldBe` Nothing
    diagnose request 403 complete `shouldBe` Nothing
  it "keeps unknown trade update tags explicit (bars have no enum field)" $
    eitherDecodeStrict' "\"future-status\"" `shouldBe` Right (UnknownUpdate "future-status")
