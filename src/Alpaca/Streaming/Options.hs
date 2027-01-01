{-# LANGUAGE OverloadedStrings #-}

-- | Pure MessagePack contracts for Alpaca OPRA and indicative option streams.
-- Frames and outbound commands are binary; no WebSocket/TLS transport here.
module Alpaca.Streaming.Options
  ( OptionTrade (..)
  , OptionQuote (..)
  , OptionMessage (..)
  , decodeOptionFrame
  , optionAuthFrame
  , optionSubscriptionFrame
  ) where

import Data.Aeson (FromJSON (..), Value (..), withObject, (.:))
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.Aeson as Aeson
import Data.Aeson.Types (Parser, parseEither)
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Lazy as LazyByteString
import Data.Char (isControl)
import Data.MessagePack (Object (..), pack)
import Data.Scientific (Scientific)
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time (UTCTime)
import qualified Data.Vector as Vector

import Alpaca.MarketData.Time (timestamp, timeText)
import Alpaca.Streaming.Fields (eventSymbol, nonNegative)
import Alpaca.Streaming.MessagePack (unpackFrame)
import Alpaca.Streaming.MarketData
  ( StreamChannel, StreamFeed (..), StreamMessage (..)
  , SubscriptionAction, subscriptionMessage
  )

-- Apply the same UTC year range to offset strings and binary timestamps.
optionTime :: Aeson.Object -> Parser UTCTime
optionTime fields = do
  instant <- timestamp fields
  either (fail . Text.unpack) (const (pure instant)) (timeText instant)

-- | Option execution decoded from the binary feed. Size counts contracts.
-- Reject the batch for an empty or wildcard symbol, commas, whitespace
-- or controls in a symbol, or a negative price or size. Zero passes the
-- sign check.
-- REST sizes use Word32. Stream sizes can be larger.
-- Check the range before narrowing an Integer during reconciliation.
data OptionTrade
  = -- | One reported contract execution.
    OptionTrade
      { optionTradeSymbol :: Text -- ^ Provider symbol identifying the instrument.
      , optionTradeTime :: UTCTime -- ^ UTC timestamp of the observation.
      , optionTradePrice :: Scientific -- ^ Execution price.
      , optionTradeSize :: Integer -- ^ Quantity executed in contracts.
      , optionTradeExchange :: Text -- ^ Exchange or venue associated with the observation.
      , optionTradeCondition :: Text -- ^ Condition code supplied by the feed.
      }
  deriving (Eq, Show)

instance FromJSON OptionTrade where
  parseJSON = withObject "OptionTrade" $ \o ->
    OptionTrade <$> eventSymbol o <*> optionTime o <*> nonNegative o "p"
      <*> nonNegative o "s" <*> o .: "x" <*> o .: "c"

-- | Two-sided contract quote with the venue and size of each side.
-- Reject the batch for an empty or wildcard symbol, commas, whitespace
-- or controls in a symbol, or a negative price or size. Zero passes the
-- sign check.
-- REST sizes use Word32. Stream sizes can be larger.
-- Check the range before narrowing an Integer during reconciliation.
data OptionQuote
  = -- | Quote for one option contract.
    OptionQuote
      { optionQuoteSymbol :: Text -- ^ Provider symbol identifying the instrument.
      , optionQuoteTime :: UTCTime -- ^ UTC timestamp of the observation.
      , optionQuoteBidExchange :: Text -- ^ Venue quoting the bid.
      , optionQuoteBidPrice :: Scientific -- ^ Quoted buying price.
      , optionQuoteBidSize :: Integer -- ^ Quantity available at the bid in contracts.
      , optionQuoteAskExchange :: Text -- ^ Venue quoting the ask.
      , optionQuoteAskPrice :: Scientific -- ^ Quoted selling price.
      , optionQuoteAskSize :: Integer -- ^ Quantity available at the ask in contracts.
      , optionQuoteCondition :: Text -- ^ Condition code supplied by the feed.
      }
  deriving (Eq, Show)

instance FromJSON OptionQuote where
  parseJSON = withObject "OptionQuote" $ \o ->
    OptionQuote <$> eventSymbol o <*> optionTime o
      <*> o .: "bx" <*> nonNegative o "bp" <*> nonNegative o "bs"
      <*> o .: "ax" <*> nonNegative o "ap" <*> nonNegative o "as" <*> o .: "c"

-- | Known and unknown data events retain a parsed JSON-shaped Value.
-- Success and error controls drop extra fields. Subscription controls
-- decode channel arrays through 'StreamMessage'.
-- This is structural preservation, not original wire bytes or float bits.
-- Only supported values survive decoding. Even an unknown field fails
-- the batch if it contains binary data, a non-finite float, duplicate or
-- non-text map keys, or an unsupported extension. Timestamp extensions
-- are accepted only in the top-level event time field @t@.
data OptionMessage
  = OptionTradeEvent OptionTrade Value -- ^ Option execution and original parsed value.
  | OptionQuoteEvent OptionQuote Value -- ^ Option quote and original parsed value.
  | OptionControl StreamMessage -- ^ Session notice on the option connection.
  | OptionUnknown Text Value -- ^ Unrecognized option tag and parsed value.
  deriving (Eq, Show)

-- | One MessagePack frame encodes an array of event maps, exactly as for
-- stock/crypto JSON frames, but in binary. Accept RFC 3339 strings or
-- MessagePack Timestamp (-1, 32/64/96 bits) in the event time field.
-- Extension times are normalized to UTC text in the retained value.
-- Known trade and quote timestamps allow at most nine fractional digits
-- on RFC 3339 input. The normalized UTC year must be 0000–9999.
-- An unsupported feed, malformed binary input or invalid known row
-- returns 'Left' without a partial batch.
-- See 'OptionMessage' for unsupported values, including in extra fields.
-- Nesting deeper than 64 is rejected.
decodeOptionFrame :: StreamFeed -> ByteString.ByteString -> Either String [OptionMessage]
decodeOptionFrame feed input
  | not (optionFeed feed) = Left "option MessagePack requires OPRA or indicative feed"
  | otherwise = do
      json <- unpackFrame input
      frame <- parseEither parseJSON json :: Either String [StreamMessage]
      traverse fromStreamMessage frame

fromStreamMessage :: StreamMessage -> Either String OptionMessage
fromStreamMessage message = case message of
  StreamData tag raw -> case tag of
    "t" -> OptionTradeEvent <$> parseEither parseJSON raw <*> pure raw
    "q" -> OptionQuoteEvent <$> parseEither parseJSON raw <*> pure raw
    _ -> Right (OptionUnknown tag raw)
  other -> Right (OptionControl other)

-- | Encode option auth directly to MessagePack. The caller owns credentials,
-- transport and redaction. Send the returned ByteString as binary
-- MessagePack. Its 'show' output can expose credentials. Never log it.
-- A blank key or secret, or any control character in either, returns
-- 'Left'. A locally encoded frame does not establish access.
optionAuthFrame :: Text -> Text -> Either Text ByteString.ByteString
optionAuthFrame key secret
  | bad key = Left "authentication key must be nonblank and contain no controls"
  | bad secret = Left "authentication secret must be nonblank and contain no controls"
  | otherwise = Right $ LazyByteString.toStrict $ pack $
      ObjectMap $ Vector.fromList
        [ (ObjectStr "action", ObjectStr "auth")
        , (ObjectStr "key", ObjectStr key)
        , (ObjectStr "secret", ObjectStr secret)
        ]
  where
    bad value = Text.null (Text.strip value) || Text.any isControl value

-- | Reuse the feed-specific validator. Wildcard option quotes fail
-- locally with 'Left' before encoding. Code 413 is a server response
-- only if such a request reaches the provider. Emit binary only.
-- No JSON request frame can escape this constructor.
optionSubscriptionFrame
  :: StreamFeed -> SubscriptionAction -> [(StreamChannel, [Text])]
  -> Either Text ByteString.ByteString
optionSubscriptionFrame feed action channels
  | not (optionFeed feed) = Left "option MessagePack requires OPRA or indicative feed"
  | otherwise = do
      json <- subscriptionMessage feed action channels
      value <- jsonToMsgpack json
      pure $ LazyByteString.toStrict $ pack value

optionFeed :: StreamFeed -> Bool
optionFeed OptionOpra = True
optionFeed OptionIndicative = True
optionFeed _ = False

-- | Convert only the JSON subset used by outgoing subscription commands;
-- intentionally reject numeric payloads rather than accidentally round them.
jsonToMsgpack :: Value -> Either Text Object
jsonToMsgpack value = case value of
  String s -> Right (ObjectStr s)
  Bool b -> Right (ObjectBool b)
  Null -> Right ObjectNil
  Array a -> ObjectArray <$> traverse jsonToMsgpack a
  Object o -> do
    pairs <- traverse pair (KeyMap.toList o)
    pure (ObjectMap $ Vector.fromList pairs)
    where
      pair (key, field) = do
        packed <- jsonToMsgpack field
        pure (ObjectStr (Key.toText key), packed)
  Number _ -> Left "numeric field is not permitted in option subscription command"
