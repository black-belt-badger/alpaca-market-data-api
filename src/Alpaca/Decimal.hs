{-# LANGUAGE OverloadedStrings #-}

-- | Lossless decimal wire values. No floating-point conversions.
module Alpaca.Decimal
  ( Decimal, decimalText, parseDecimal, positiveDecimal
  , boundedPercentage
  ) where

import Data.Aeson (FromJSON (..), ToJSON (..), withText)
import Data.Text (Text)
import qualified Data.Text as Text

-- | Plain decimal text with up to 64 characters. Equality and ordering compare
-- the original spelling, including trailing zeros. Use a numeric conversion
-- before comparing magnitudes.
newtype Decimal = Decimal
  { decimalText :: Text -- ^ Original validated spelling, including any fractional zeros.
  } deriving (Eq, Ord, Show)

-- | Strict plain decimal, without whitespace, exponent, or leading '+';
-- response values may be zero or negative.
parseDecimal :: Text -> Either Text Decimal
parseDecimal value
  | Text.null value || Text.length value > 64 = Left "decimal length must be 1..64"
  | Text.any (not . asciiDigit) whole = Left "invalid decimal digits"
  | Text.null whole = Left "missing integer digits"
  | length dots > 1 = Left "invalid decimal format"
  | not (null dots) && (Text.null fractional || Text.any (not . asciiDigit) fractional) =
      Left "invalid fractional digits"
  | otherwise = Right (Decimal value)
  where
    unsigned = if Text.isPrefixOf "-" value
      then Text.drop 1 value else value
    (whole, rest) = Text.breakOn "." unsigned
    fractional = Text.drop 1 rest
    dots = if Text.null rest then [] else [()]
    asciiDigit c = c >= '0' && c <= '9'

-- | Require a strictly positive value without changing its precision.
positiveDecimal :: Text -> Either Text Decimal
positiveDecimal value = do
  decimal <- parseDecimal value
  if Text.isPrefixOf "-" value || Text.all (\c -> c == '0' || c == '.') value
    then Left "amount must be positive"
    else Right decimal

-- | Require a percentage in @(0, 100]@ with at most nine decimal places.
boundedPercentage :: Text -> Either Text Decimal
boundedPercentage value = do
  decimal <- positiveDecimal value
  let (whole, fractionWithDot) = Text.breakOn "." value
      fraction = Text.drop 1 fractionWithDot
      magnitude = read (Text.unpack whole) :: Integer
  if Text.length fraction > 9 || magnitude > 100 ||
     (magnitude == 100 && Text.any (/= '0') fraction)
    then Left "percentage must be at most 100 with up to 9 decimals"
    else Right decimal

-- | Validate a JSON string without converting it through a floating-point number.
instance FromJSON Decimal where
  parseJSON = withText "Decimal" $ \value ->
    either (fail . Text.unpack) pure (parseDecimal value)

-- | Encode the original text as a JSON string, preserving trailing zeros.
instance ToJSON Decimal where
  toJSON = toJSON . decimalText
