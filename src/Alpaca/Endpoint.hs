-- | Pure HTTP endpoint descriptions and status-aware response handling.
module Alpaca.Endpoint
  ( Method (..), Endpoint (..), RequestBody (..), ResponseSpec (..)
  , ResponseError (..), encodedBody, decodeResponse, decodeHttpResponse
  ) where

import Data.Aeson (FromJSON, ToJSON, encode)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as LBS
import Data.Text (Text)
import Alpaca.Json (decodeUniqueJson)
import Alpaca.Models (ApiError)

data Method = GET | POST | PUT | PATCH | DELETE deriving (Eq, Show)

data RequestBody a = NoBody | JsonBody a deriving (Eq, Show)

-- | Successful JSON responses and endpoints that return no content.
data ResponseSpec response = JsonResponse Int | EmptyResponse Int response
  deriving (Eq, Show)

data Endpoint request response = Endpoint
  { endpointMethod :: Method
  , endpointPath :: [Text]
  , endpointQuery :: [(Text, Text)]
  , endpointBody :: RequestBody request
  , endpointResponse :: ResponseSpec response
  } deriving (Eq, Show)

data ResponseError
  = UnexpectedStatus Int (Maybe ApiError)
  | InvalidJson String
  | UnexpectedBody
  deriving (Eq, Show)

encodedBody :: ToJSON request => Endpoint request response -> Maybe LBS.ByteString
encodedBody endpoint = case endpointBody endpoint of
  NoBody -> Nothing
  JsonBody body -> Just (encode body)

-- | Raw JSON parsing without HTTP status checks, for fixtures and pure callers.
decodeResponse :: FromJSON response
               => Endpoint request response -> BS.ByteString -> Either String response
decodeResponse _ = decodeUniqueJson

-- | The caller still owns transport, headers and URL encoding. Never interpret
-- non-success statuses as a successful response, even when the payload is JSON.
decodeHttpResponse :: FromJSON response
                   => Endpoint request response -> Int -> BS.ByteString
                   -> Either ResponseError response
decodeHttpResponse endpoint status body =
  case endpointResponse endpoint of
    JsonResponse expected
      | status == expected -> either (Left . InvalidJson) Right (decodeUniqueJson body)
    EmptyResponse expected value
      | status == expected ->
          if BS.null body then Right value else Left UnexpectedBody
    _ -> Left (UnexpectedStatus status (either (const Nothing) Just (decodeUniqueJson body)))
