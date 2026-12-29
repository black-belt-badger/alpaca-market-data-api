{-# LANGUAGE OverloadedStrings #-}

-- Decode the JSON-shaped subset used by options, plus Timestamp.
-- msgpack-1.0's generic Object decoder narrows uint64 to machine Int.
module Alpaca.Streaming.MessagePack (unpackFrame) where

import Control.Monad (replicateM, unless, when)
import Data.Aeson (Value (..))
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Binary.Get
  ( Get, bytesRead, getWord8, getWord16be, getWord32be, getWord64be, getInt64be
  , lookAhead, runGetOrFail )
import Data.Bits (shiftR, (.&.))
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as LBS
import qualified Data.MessagePack.Get as MP
import Data.Scientific (fromFloatDigits)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import Alpaca.MarketData.Time (timeText)

unpackFrame :: BS.ByteString -> Either String Value
unpackFrame input = case runGetOrFail (value 0 False) (LBS.fromStrict input) of
  Left (_, _, problem) -> Left ("invalid MessagePack frame: " ++ problem)
  Right (rest, _, result)
    | LBS.null rest -> Right result
    | otherwise -> Left "trailing bytes after MessagePack frame"
  where
    value :: Int -> Bool -> Get Value
    value depth timeField = do
      when (depth > 64) $ fail "excessive nesting"
      tag <- lookAhead getWord8
      -- A container cannot have more elements than the remaining bytes.
      -- Check 32-bit lengths before allocating a vector for them.
      when (tag == 0xdd || tag == 0xdf) $ do
        count <- lookAhead (getWord8 >> getWord32be)
        offset <- bytesRead
        when (fromIntegral count > fromIntegral (BS.length input) - offset) $
          fail "invalid container length"
      case tag of
        0xc0 -> Null <$ MP.getNil
        0xc2 -> Bool <$> MP.getBool
        0xc3 -> Bool <$> MP.getBool
        0xca -> MP.getFloat >>= finite
        0xcb -> MP.getDouble >>= finite
        0xcf -> getWord8 >> Number . fromIntegral <$> getWord64be
        _ | tag < 0x80 || tag >= 0xe0 || (tag >= 0xcc && tag <= 0xd3) ->
              Number . fromIntegral <$> MP.getInt64
          | tag .&. 0xe0 == 0xa0 || (tag >= 0xd9 && tag <= 0xdb) ->
              String <$> MP.getStr
          | tag .&. 0xf0 == 0x90 || tag == 0xdc || tag == 0xdd ->
              Array <$> MP.getArray (value (depth + 1) False)
          | tag .&. 0xf0 == 0x80 || tag == 0xde || tag == 0xdf -> do
              header <- getWord8
              count <- case header of
                0xde -> fromIntegral <$> getWord16be
                0xdf -> fromIntegral <$> getWord32be
                _ -> pure (fromIntegral (header .&. 0xf))
              fields <- replicateM count $ do
                key <- MP.getStr
                field <- value (depth + 1) (depth == 1 && key == "t")
                pure (Key.fromText key, field)
              let result = KeyMap.fromList fields
              unless (KeyMap.size result == count) $ fail "duplicate map key"
              pure (Object result)
          | timeField -> timestampExtension
          | otherwise -> fail "unsupported value"

    finite n
      | isNaN n || isInfinite n = fail "non-finite number"
      | otherwise = pure (Number (fromFloatDigits n))

timestampExtension :: Get Value
timestampExtension = do
  (kind, payload) <- MP.getExt
  unless (kind == 0xff) $ fail "unknown timestamp extension"
  let parse :: Get (Integer, Integer)
      parse = case BS.length payload of
        4 -> do
          seconds <- getWord32be
          pure (toInteger seconds, 0)
        8 -> do
          packed <- getWord64be
          pure (toInteger (packed .&. 0x3ffffffff), toInteger (packed `shiftR` 34))
        12 -> do
          nanos <- getWord32be
          seconds <- getInt64be
          pure (toInteger seconds, toInteger nanos)
        _ -> fail "invalid timestamp width"
  case runGetOrFail parse (LBS.fromStrict payload) of
    Right (_, _, (seconds, nanos)) | nanos < 1000000000 -> do
      let instant = posixSecondsToUTCTime (fromInteger seconds + fromInteger nanos / 1000000000)
      either (const (fail "timestamp outside RFC 3339 range")) (pure . String) (timeText instant)
    _ -> fail "invalid timestamp"
