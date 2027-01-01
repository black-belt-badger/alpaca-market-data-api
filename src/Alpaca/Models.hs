{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Shared models for common API response conventions.
module Alpaca.Models (ApiError (..), PageToken (..)) where

import Data.Aeson (FromJSON (..), ToJSON (..), withObject, (.:), (.:?), (.=), object)
import Data.Text (Text)
import GHC.Generics (Generic)

-- | Structured provider error. The message is external input and may contain
-- request details. Avoid including it in public diagnostics.
data ApiError
  = -- | Preserve the message even if the numeric code is absent.
    ApiError
      { errorCode :: Maybe Int -- ^ Optional numeric code from the JSON body.
      , errorMessage :: Text -- ^ Provider diagnostic text. Treat it as untrusted input.
      }
  deriving (Eq, Show, Generic)

instance FromJSON ApiError where
  parseJSON = withObject "ApiError" $ \o ->
    ApiError <$> o .:? "code" <*> o .: "message"

-- | An absent numeric code is encoded explicitly as JSON null.
instance ToJSON ApiError where
  toJSON (ApiError code message) =
    object ["code" .= code, "message" .= message]

-- | Pagination token used by APIs that support next_page_token.
-- A standalone token can contain empty text. Validate restored tokens
-- before resuming since continuation helpers treat empty as terminal.
-- Derived Show includes the raw token. Redact it in enclosing queries,
-- pages and request descriptions before logging.
newtype PageToken
  = -- | Preserve the cursor exactly, without interpreting or pre-encoding it.
    PageToken
      { unPageToken :: Text -- ^ Opaque continuation value. Preserve it without logging it.
      }
  deriving (Eq, Show)

instance FromJSON PageToken where
  parseJSON value = PageToken <$> parseJSON value

instance ToJSON PageToken where
  toJSON (PageToken token) = toJSON token
