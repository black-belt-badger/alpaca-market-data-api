{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Shared models for common API response conventions.
module Alpaca.Models (ApiError (..), PageToken (..)) where

import Data.Aeson (FromJSON (..), ToJSON (..), withObject, (.:), (.:?), (.=), object)
import Data.Text (Text)
import GHC.Generics (Generic)

data ApiError = ApiError
  { errorCode :: Maybe Int
  , errorMessage :: Text
  } deriving (Eq, Show, Generic)

instance FromJSON ApiError where
  parseJSON = withObject "ApiError" $ \o ->
    ApiError <$> o .:? "code" <*> o .: "message"

instance ToJSON ApiError where
  toJSON (ApiError code message) =
    object ["code" .= code, "message" .= message]

-- | Pagination token used by APIs that support next_page_token.
newtype PageToken = PageToken { unPageToken :: Text }
  deriving (Eq, Show)

instance FromJSON PageToken where
  parseJSON value = PageToken <$> parseJSON value

instance ToJSON PageToken where
  toJSON (PageToken token) = toJSON token
