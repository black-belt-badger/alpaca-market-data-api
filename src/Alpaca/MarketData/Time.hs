{-# LANGUAGE OverloadedStrings #-}

-- | Wire formats for history bounds, auction dates and timestamps.
module Alpaca.MarketData.Time
  ( dayText, timeText, parseDay, parseDayAt, timestamp, timestampAt, articleTime ) where

import Control.Monad (unless, when)
import Data.Aeson (Key, Object, Value (String), parseJSON, (.:))
import Data.Aeson.Types (Parser)
import Data.Char (isDigit)
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time (Day, UTCTime (..), addDays, defaultTimeLocale, formatTime, toGregorian)

dayText :: Day -> Either Text Text
dayText d = do
  let (year,_,_) = toGregorian d
  when (year < 0 || year > 9999) $ Left "date must have a four-digit year"
  pure (Text.pack (formatTime defaultTimeLocale "%04Y-%m-%d" d))

timeText :: UTCTime -> Either Text Text
timeText t = do
  day <- dayText (utctDay t)
  unless (validUTC t) $ Left "invalid UTC time"
  pure (day <> Text.pack (formatTime defaultTimeLocale "T%H:%M:%S%QZ" t))

-- A leap second is only possible at the end of a UTC month. This checks
-- placement without depending on an external list of announced leaps.
validUTC :: UTCTime -> Bool
validUTC t = seconds >= 0 && (seconds < 86400 || (seconds < 86401 && tomorrow == 1))
  where
    seconds = utctDayTime t
    (_,_,tomorrow) = toGregorian (addDays 1 (utctDay t))

-- Aeson's Day parser permits signed or expanded years. Require the exact
-- wire spelling as well as a valid calendar date.
parseDay :: Object -> Parser Day
parseDay = parseDayAt "d"

parseDayAt :: Key -> Object -> Parser Day
parseDayAt key obj = do
  raw <- obj .: key
  unless (Text.length raw == 10) $ fail "expected a date in YYYY-MM-DD format"
  day <- parseJSON (String raw)
  unless (dayText day == Right raw) $ fail "expected a date in YYYY-MM-DD format"
  pure day

-- Aeson's timestamp parser also accepts HH:MM and shortened offsets.
-- Check the spelling before delegating calendar and offset conversion.
timestamp :: Object -> Parser UTCTime
timestamp = timestampAt "t"

timestampAt :: Key -> Object -> Parser UTCTime
timestampAt = parseTimeField checkNanos
  where
    checkNanos fraction = do
      when (Text.length fraction > 9) $ fail "expected at most nine fractional digits"
      pure fraction

-- RFC 3339 permits arbitrary fractional precision for news. Validate the
-- entire fraction before projecting to UTCTime's picosecond resolution.
articleTime :: Key -> Object -> Parser UTCTime
articleTime = parseTimeField (pure . Text.take 12)

parseTimeField :: (Text -> Parser Text) -> Key -> Object -> Parser UTCTime
parseTimeField precision key obj = do
  raw <- Text.toUpper <$> obj .: key
  let (whole, rest) = Text.splitAt 19 raw
  (fraction, zone) <- case Text.stripPrefix "." rest of
    Nothing -> pure ("",rest)
    Just suffix -> do
      let (digits, offset) = Text.span isDigit suffix
      when (Text.null digits) $ fail "expected fractional digits"
      kept <- precision digits
      pure ("." <> kept,offset)
  let validZone = zone == "Z" || (Text.length zone == 6 && Text.index zone 3 == ':')
  unless (Text.length whole == 19 && Text.index whole 10 == 'T'
          && Text.index whole 16 == ':' && validZone) $
    fail "expected an RFC 3339 timestamp"
  t <- parseJSON (String (whole <> fraction <> zone))
  -- A misplaced :60 can normalize to :00 of the following minute.
  let leap = Text.drop 17 whole == "60"
  unless (validUTC t && leap == (utctDayTime t >= 86400)) $ fail "invalid UTC leap second"
  pure t
