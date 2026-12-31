module Alpaca.Json (decodeUniqueJson) where

import Data.Aeson (FromJSON (..))
import Data.Aeson.Decoding (toEitherValue)
import Data.Aeson.Decoding.ByteString (bsToTokens)
import Data.Aeson.Decoding.Tokens (Tokens (..), TkArray (..), TkRecord (..))
import Data.Aeson.Types (parseEither)
import qualified Data.ByteString as BS
import qualified Data.Set as Set

decodeUniqueJson :: FromJSON a => BS.ByteString -> Either String a
decodeUniqueJson bytes = do
  let tokens = bsToTokens bytes
  rest <- uniqueKeys tokens
  if BS.all (`elem` [9,10,13,32]) rest
    then toEitherValue tokens >>= parseEither parseJSON . fst
    else Left "trailing bytes after JSON value"

-- Aeson's Value has already collapsed duplicate keys. Check decoded keys
-- before that conversion so contradictory fields cannot pass.
uniqueKeys :: Tokens k String -> Either String k
uniqueKeys tokens = case tokens of
  TkErr e -> Left e
  TkLit _ k -> Right k
  TkNumber _ k -> Right k
  TkText _ k -> Right k
  TkArrayOpen items -> array items
  TkRecordOpen fields -> record Set.empty fields
  where
    array (TkArrayErr e) = Left e
    array (TkArrayEnd k) = Right k
    array (TkItem item) = uniqueKeys item >>= array
    record _ (TkRecordErr e) = Left e
    record _ (TkRecordEnd k) = Right k
    record seen (TkPair key item)
      | Set.member key seen = Left "duplicate JSON object key"
      | otherwise = uniqueKeys item >>= record (Set.insert key seen)
