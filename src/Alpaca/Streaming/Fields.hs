{-# LANGUAGE OverloadedStrings #-}

-- Shared checks for individual stream fields, independent of entitlement.
module Alpaca.Streaming.Fields (invalidSymbol, invalidEventSymbol, eventSymbol, nonNegative) where

import Control.Monad (when)
import Data.Aeson (FromJSON, Key, Object, (.:))
import Data.Aeson.Types (Parser)
import Data.Char (isControl, isSpace)
import Data.Text (Text)
import qualified Data.Text as Text

invalidSymbol :: Text -> Bool
invalidSymbol value = Text.null value || Text.any invalid value
  where invalid c = isSpace c || isControl c || c == ','

invalidEventSymbol :: Text -> Bool
invalidEventSymbol name = invalidSymbol name || name == "*"

eventSymbol :: Object -> Parser Text
eventSymbol o = do
  name <- o .: "S"
  when (invalidEventSymbol name) $ fail "expected an event symbol"
  pure name

nonNegative :: (FromJSON a, Ord a, Num a) => Object -> Key -> Parser a
nonNegative o key = do
  value <- o .: key
  when (value < 0) $ fail "negative market value"
  pure value
