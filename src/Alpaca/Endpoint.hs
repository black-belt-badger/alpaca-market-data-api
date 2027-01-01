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

-- | HTTP verb in the pure request description. The transport chooses the host.
data Method
  = GET -- ^ Retrieve a resource.
  | POST -- ^ Submit a request body.
  | PUT -- ^ Replace a resource.
  | PATCH -- ^ Update selected fields.
  | DELETE -- ^ Remove a resource.
  deriving (Eq, Show)

-- | Optional JSON payload. A bodyless request sends no JSON bytes.
data RequestBody a
  = NoBody -- ^ Omit the body.
  | JsonBody a -- ^ Encode the supplied value as JSON.
  deriving (Eq, Show)

-- | Successful JSON responses and endpoints that return no content.
data ResponseSpec response
  = JsonResponse Int -- ^ Expected status for a JSON response.
  | EmptyResponse Int response -- ^ Expected status and result to use when no bytes arrive.
  deriving (Eq, Show)

-- | Request components paired with the expected status and body format.
-- The transport supplies credentials and encodes path segments and query parameters.
-- Derived Show includes raw query values such as @page_token@ and may
-- expose request bodies. Redact sensitive fields before logging.
data Endpoint request response
  = -- | Describe the request and its success contract without performing IO.
    Endpoint
      { endpointMethod :: Method -- ^ HTTP verb for this operation.
      , endpointPath :: [Text] -- ^ Path segments before URL encoding.
      , endpointQuery :: [(Text, Text)] -- ^ Query pairs before transport encoding.
      , endpointBody :: RequestBody request -- ^ Payload to encode, if present.
      , endpointResponse :: ResponseSpec response -- ^ Expected status and successful body shape.
      }
  deriving (Eq, Show)

-- | A status mismatch, invalid JSON or content where none was expected.
data ResponseError
  = UnexpectedStatus Int (Maybe ApiError) -- ^ Actual status with a structured error if decoding succeeded.
  | InvalidJson String -- ^ JSON syntax, duplicate key or typed decoding failure at the expected status. Even valid JSON can fail the schema.
  | UnexpectedBody -- ^ Received bytes for a response declared empty.
  deriving (Eq, Show)

-- | Encode a JSON request as lazy bytes. Return 'Nothing' for 'NoBody'.
encodedBody :: ToJSON request => Endpoint request response -> Maybe LBS.ByteString
encodedBody endpoint = case endpointBody endpoint of
  NoBody -> Nothing
  JsonBody body -> Just (encode body)

-- | Raw JSON parsing without HTTP status checks, for fixtures and pure callers.
-- Ignore the whole endpoint, including 'EmptyResponse'. Reject duplicate
-- JSON object keys before typed decoding. Use 'decodeHttpResponse' to
-- enforce the configured status and body contract.
decodeResponse :: FromJSON response
               => Endpoint request response -> BS.ByteString -> Either String response
decodeResponse _ = decodeUniqueJson

-- | Match the configured status exactly, then check the declared body format.
-- A different status yields 'UnexpectedStatus'. The configured status can be
-- any 'Int', including a non-2xx value. The caller handles transport, headers
-- and URL encoding.
-- Success checks the configured status and decoded shape. It does not
-- correlate symbols, returned currency, market or time range with the
-- request. Compare them where applicable, allowing for symbol mapping
-- and missing observations.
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
