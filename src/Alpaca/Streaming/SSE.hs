{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Pure, incremental UTF-8 server-sent event framing. Use a fresh decoder
-- per connection. The transport controls timeouts and memory limits for
-- unterminated lines and records. JSON interpretation is a separate step.
module Alpaca.Streaming.SSE
  ( SSEDecoder, newSSEDecoder, feedSSE, finishSSE, SSEError (..), SSERecord (..)
  , retryMilliseconds
  ) where

import qualified Data.ByteString as BS
import Data.Char (isDigit)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as UTF8

-- | A blank-line-terminated message with at least one @data@ field.
-- Multiple data lines are joined by LF. The SSE @id@ persists across
-- records and is independent of any identifiers inside the payload.
-- The derived 'Show' includes both the ID and the raw data, which may
-- contain a replay cursor even in a malformed event. Omit both from logs.
data SSERecord
  = -- | A complete server-sent event with joined data lines.
    SSERecord
      { sseEvent :: Text -- ^ Event name, defaulting to @message@ when absent or empty.
      , sseId :: Text -- ^ Persistent SSE identifier, separate from the JSON payload.
      , sseData :: Text -- ^ Data lines joined with newline characters.
      }
  deriving (Eq, Show)

-- | A corrupt record or an interrupted transmission. Never dispatch a
-- partial event at EOF.
data SSEError
  = InvalidUTF8 -- ^ A record contains invalid UTF-8 bytes.
  | TruncatedSSE -- ^ EOF with an unfinished line (even control-only) or undispatched data.
  deriving (Eq, Show)

-- | Opaque connection state. A partial line is retained in reverse chunks
-- so byte-at-a-time delivery needs no repeated copying of the whole line.
data SSEDecoder = SSEDecoder
  { fragments :: ![BS.ByteString]
  , firstLine :: !Bool
  , afterCR :: !Bool
  , dataLines :: ![Text]
  , eventName :: !Text
  , lastId :: !Text
  , retryMilliseconds :: !(Maybe Text)
    -- ^ Latest valid @retry@ field as ASCII digits, without machine-integer overflow.
  , corrupt :: !Bool
  }

-- | Start a stream, accepting one leading UTF-8 BOM.
newSSEDecoder :: SSEDecoder
newSSEDecoder = SSEDecoder [] True False [] "" "" Nothing False

-- | Accept arbitrary chunks, including empty chunks and splits within
-- UTF-8 and CRLF. Each result corresponds to one complete data record or
-- corrupt block. Process in order and stop on error before checkpointing.
feedSSE :: SSEDecoder -> BS.ByteString -> (SSEDecoder, [Either SSEError SSERecord])
feedSSE initial = go initial []
  where
    go !s !acc bytes
      | BS.null bytes = (s, reverse acc)
      | afterCR s = go s { afterCR = False } acc
          (if BS.head bytes == 10 then BS.tail bytes else bytes)
      | otherwise =
          let (part,rest) = BS.break (\b -> b == 10 || b == 13) bytes
          in case BS.uncons rest of
            Nothing ->
              let !chunk = BS.copy part
              in (s { fragments = chunk : fragments s }, reverse acc)
            Just (ending,more) ->
              let line = BS.concat (reverse (part : fragments s))
                  next = s { fragments = [], firstLine = False, afterCR = ending == 13 }
                  (s',result) = case UTF8.decodeUtf8' line of
                    Left _ -> (next { corrupt = True }, Nothing)
                    Right t -> consume next (if firstLine s then stripBOM t else t)
              in go s' (maybe acc (:acc) result) more
    stripBOM t = fromMaybe t (Text.stripPrefix "\xfeff" t)

consume :: SSEDecoder -> Text -> (SSEDecoder, Maybe (Either SSEError SSERecord))
consume s line
  | Text.null line =
      let name = if Text.null (eventName s) then "message" else eventName s
          payload = Text.intercalate "\n" (reverse (dataLines s))
          result | corrupt s = Just (Left InvalidUTF8)
                 | null (dataLines s) = Nothing
                 | otherwise = Just (Right (SSERecord name (lastId s) payload))
      in (s { dataLines = [], eventName = "", corrupt = False }, result)
  | otherwise =
      let (field,suffix) = Text.breakOn ":" line
          raw = Text.drop 1 suffix
          value = fromMaybe raw (Text.stripPrefix " " raw)
          updated = case field of
            "data" -> s { dataLines = value : dataLines s }
            "event" -> s { eventName = value }
            "id" | not (Text.any (== '\0') value) -> s { lastId = value }
            "retry" | not (Text.null value) && Text.all isDigit value ->
              s { retryMilliseconds = Just value }
            _ -> s
      in (updated, Nothing)

-- | Check EOF after the last chunk. A final CR already ended its line.
-- Completed comments and control-only lines need no dispatch.
-- Even a control-only line without a terminator yields 'TruncatedSSE'.
-- UTF-8 is checked at line boundaries. Check every 'feedSSE' result.
-- Only corruption detected in the still-pending block takes precedence
-- at EOF. Errors already emitted need not be returned again. An invalid
-- byte on an unfinished line alone therefore yields 'TruncatedSSE'.
-- An empty stream succeeds. Success proves neither delivery nor that
-- a requested time or event ID boundary was reached.
finishSSE :: SSEDecoder -> Either SSEError ()
finishSSE s
  | corrupt s = Left InvalidUTF8
  | not (null (fragments s) && null (dataLines s)) =
      Left TruncatedSSE
  | otherwise = Right ()
