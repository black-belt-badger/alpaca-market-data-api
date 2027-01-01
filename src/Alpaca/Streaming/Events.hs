{-# LANGUAGE OverloadedStrings #-}

-- | Stock, crypto and event contract data layered over the JSON
-- WebSocket envelope. This module does not open a socket or own a stream.
--
-- An RFC 3339 offset can move a decoded instant outside UTC years
-- 0000–9999. Successful response decoding need not make a timestamp
-- a valid request bound. Check the result of the request builder.
module Alpaca.Streaming.Events
  ( TypedStreamEvent (..)
  , MarketPayload (..)
  , StockTrade (..)
  , CryptoTrade (..)
  , StockQuote (..)
  , CryptoQuote (..)
  , MarketBar (..)
  , BarKind (..)
  , StockCorrection (..)
  , StockCancelError (..)
  , StockStatus (..)
  , StockLuld (..)
  , StockImbalance (..)
  , KalshiTrade (..), KalshiQuote (..), OutcomeLevel (..)
  , BookLevel (..)
  , CryptoOrderbook (..)
  , levelDeletes
  , Orderbook, bookSymbol, bookBids, bookAsks, applyOrderbook
  , decodeTypedFrame
  , decodeTypedMessages
  ) where

import Control.Monad (unless, when)
import Data.Aeson
  ( FromJSON (..), Key, Object, Value, withObject, (.:), (.:!) )
import Data.Aeson.Types (Parser, parseEither)
import qualified Data.ByteString as ByteString
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Scientific (Scientific, isInteger)
import Data.Text (Text)
import Data.Time (UTCTime)

import Alpaca.MarketData.EventContracts (Exchange, TakerSide)
import Alpaca.MarketData.Time (timestamp)
import Alpaca.Streaming.Fields (eventSymbol, nonNegative)
import Alpaca.Streaming.MarketData
  ( StreamFeed (..), StreamMessage (..), decodeJsonFrame, isStockStream )

-- | Known payloads retain the original parsed JSON Value so any additional
-- provider fields remain accessible. This is structural, not byte-exact.
data TypedStreamEvent
  = MarketDataEvent MarketPayload Value -- ^ Typed update and its original parsed value.
  | MarketControl StreamMessage -- ^ Session control message instead of a price update.
  | UnknownMarketEvent Text Value -- ^ Unrecognized tag with its parsed object.
  deriving (Eq, Show)

-- | One typed market update. Retain the surrounding event for the parsed wire value.
data MarketPayload
  = StockTradeEvent StockTrade -- ^ US equity execution.
  | CryptoTradeEvent CryptoTrade -- ^ Currency pair execution.
  | StockQuoteEvent StockQuote -- ^ Stock bid and ask update.
  | CryptoQuoteEvent CryptoQuote -- ^ Crypto bid and ask update.
  | StockBarEvent BarKind MarketBar -- ^ Stock interval and bar values.
  | CryptoBarEvent BarKind MarketBar -- ^ Crypto interval and bar values.
  | StockCorrectionEvent StockCorrection -- ^ Revised details of a reported stock trade.
  | StockCancelErrorEvent StockCancelError -- ^ Cancellation or error for an earlier execution.
  | StockStatusEvent StockStatus -- ^ Trading status change.
  | StockLuldEvent StockLuld -- ^ New trading bands.
  | StockImbalanceEvent StockImbalance -- ^ Stock imbalance update.
  | KalshiTradeEvent KalshiTrade -- ^ Trade between YES and NO participants.
  | KalshiQuoteEvent KalshiQuote -- ^ Quotes for the two contract outcomes.
  | CryptoOrderbookEvent CryptoOrderbook -- ^ Snapshot or delta for a currency pair.
  deriving (Eq, Show)

-- | Reported stock execution, including the reporting exchange and tape.
-- The exchange, conditions and tape can be omitted. Explicit null fails.
-- Reject the batch for an empty or wildcard symbol, commas, whitespace
-- or controls in a symbol, or a negative price or size. Zero passes the
-- sign check.
-- The stream ID has no sign check. REST uses Word64 for IDs and Word32 for sizes.
-- Check the range before narrowing an Integer during reconciliation.
data StockTrade
  = -- | Report a stock execution with venue and trade identifiers.
    StockTrade
      { stockTradeSymbol :: Text -- ^ Provider symbol identifying the instrument.
      , stockTradeId :: Integer -- ^ Execution identifier assigned by the provider or venue.
      , stockTradeExchange :: Maybe Text -- ^ Exchange or venue associated with the observation.
      , stockTradePrice :: Scientific -- ^ Execution price.
      , stockTradeSize :: Integer -- ^ Quantity executed in shares.
      , stockTradeConditions :: Maybe [Text] -- ^ Condition codes supplied with the observation.
      , stockTradeTime :: UTCTime -- ^ UTC timestamp of the observation. RFC 3339, at most nine fractional digits.
      , stockTradeTape :: Maybe Text -- ^ Reporting tape code.
      }
  deriving (Eq, Show)

instance FromJSON StockTrade where
  parseJSON = withObject "StockTrade" $ \o ->
    StockTrade <$> eventSymbol o <*> o .: "i" <*> o .:! "x"
      <*> nonNegative o "p" <*> nonNegative o "s" <*> o .:! "c"
      <*> timestamp o <*> o .:! "z"

-- | Execution for a currency pair. Sizes may be fractional.
-- The taker side may be missing. Explicit null fails.
-- Any supplied text is preserved, including unfamiliar taker-side labels.
-- Reject the batch for an empty or wildcard symbol, commas, whitespace
-- or controls in a symbol, or a negative price or size. Zero passes the
-- sign check.
-- The stream ID has no sign check. REST trade IDs must fit Int64.
-- Check the range before narrowing an Integer during reconciliation.
data CryptoTrade
  = -- | One execution with its taker side.
    CryptoTrade
      { cryptoTradeSymbol :: Text -- ^ Provider symbol identifying the instrument.
      , cryptoTradeId :: Integer -- ^ Execution identifier assigned by the provider or venue.
      , cryptoTradePrice :: Scientific -- ^ Execution price.
      , cryptoTradeSize :: Scientific -- ^ Quantity executed in the base asset.
      , cryptoTradeTime :: UTCTime -- ^ UTC timestamp of the observation. RFC 3339, at most nine fractional digits.
      , cryptoTradeTakerSide :: Maybe Text -- ^ Side that took liquidity.
      }
  deriving (Eq, Show)

instance FromJSON CryptoTrade where
  parseJSON = withObject "CryptoTrade" $ \o ->
    CryptoTrade <$> eventSymbol o <*> o .: "i" <*> nonNegative o "p"
      <*> nonNegative o "s" <*> timestamp o <*> o .:! "tks"

-- | Stock bid and ask. Each venue can be absent. The stock stream
-- reference describes sizes in round lots. Preserve the integers as sent.
-- Do not apply a REST history conversion to this stream.
-- Omit unavailable venues, conditions and tape. Explicit null fails.
-- Reject the batch for an empty or wildcard symbol, commas, whitespace
-- or controls in a symbol, or a negative price or size. Zero passes the
-- sign check.
-- REST sizes use Word32. Stream sizes may exceed that range and have different units.
-- Check the range before narrowing an Integer during reconciliation.
data StockQuote
  = -- | Represent both sides of the stock quote.
    StockQuote
      { stockQuoteSymbol :: Text -- ^ Provider symbol identifying the instrument.
      , stockQuoteBidExchange :: Maybe Text -- ^ Venue quoting the bid.
      , stockQuoteBidPrice :: Scientific -- ^ Quoted buying price.
      , stockQuoteBidSize :: Integer -- ^ Quantity available at the bid in round lots.
      , stockQuoteAskExchange :: Maybe Text -- ^ Venue quoting the ask.
      , stockQuoteAskPrice :: Scientific -- ^ Quoted selling price.
      , stockQuoteAskSize :: Integer -- ^ Quantity available at the ask in round lots.
      , stockQuoteConditions :: Maybe [Text] -- ^ Condition codes supplied with the observation.
      , stockQuoteTime :: UTCTime -- ^ UTC timestamp of the observation. RFC 3339, at most nine fractional digits.
      , stockQuoteTape :: Maybe Text -- ^ Reporting tape code.
      }
  deriving (Eq, Show)

instance FromJSON StockQuote where
  parseJSON = withObject "StockQuote" $ \o ->
    StockQuote <$> eventSymbol o <*> o .:! "bx" <*> nonNegative o "bp"
      <*> nonNegative o "bs" <*> o .:! "ax" <*> nonNegative o "ap"
      <*> nonNegative o "as" <*> o .:! "c" <*> timestamp o <*> o .:! "z"

-- | Bid and ask for a currency pair at one UTC instant.
-- Reject the batch for an empty or wildcard symbol, commas, whitespace
-- or controls in a symbol, or a negative price or size. Zero passes the
-- sign check.
data CryptoQuote
  = -- | Bid and ask for a pair at the observation time.
    CryptoQuote
      { cryptoQuoteSymbol :: Text -- ^ Provider symbol identifying the instrument.
      , cryptoQuoteBidPrice :: Scientific -- ^ Quoted buying price.
      , cryptoQuoteBidSize :: Scientific -- ^ Quantity available at the bid in the base asset.
      , cryptoQuoteAskPrice :: Scientific -- ^ Quoted selling price.
      , cryptoQuoteAskSize :: Scientific -- ^ Quantity available at the ask in the base asset.
      , cryptoQuoteTime :: UTCTime -- ^ UTC timestamp of the observation. RFC 3339, at most nine fractional digits.
      }
  deriving (Eq, Show)

instance FromJSON CryptoQuote where
  parseJSON = withObject "CryptoQuote" $ \o ->
    CryptoQuote <$> eventSymbol o <*> nonNegative o "bp" <*> nonNegative o "bs"
      <*> nonNegative o "ap" <*> nonNegative o "as" <*> timestamp o

-- | Distinguish the original minute, a later revision and the daily aggregation.
data BarKind
  = MinuteBar -- ^ Initial one-minute aggregation.
  | DailyBar -- ^ Running aggregation for the trading day.
  | UpdatedBar -- ^ Revision of a previous minute.
  deriving (Eq, Show)

-- | The shared decoder accepts nonnegative fractional volume for crypto.
-- Typed stock bar decoding additionally rejects fractional volume for
-- minute, daily and updated bars. Negative trade counts and negative
-- volume-weighted prices fail when supplied.
-- Crypto minute and running daily bars can combine trades and quote
-- midpoints, even with positive volume. A high or low need not be an
-- execution price. A bar may have no trades.
-- Prices and volume must be nonnegative. Omit an unavailable count or
-- VWAP. Explicit null for either fails.
-- Stock and option aggregation rules can select different trades for
-- open and close, high and low, and volume. A print can add volume
-- without changing any price, as with an odd-lot stock trade.
-- Minute and daily stock and option VWAP use trades eligible for both
-- high/low and volume updates. The weight can differ from bar volume.
-- Trade count follows volume eligibility. Other stock and option intervals
-- aggregate constituent bars, summing counts and weighting each constituent
-- VWAP by its bar volume. A stock interval with only an odd-lot print
-- can have executions but no bar. This emission rule is independent of
-- accepting zero-valued fields locally. The option and longer-interval
-- rules describe REST aggregation. This stream decodes stock and crypto bars.
-- Stock daily bars use the New York day. Interpret the UTC timestamp
-- with that boundary when grouping stock activity.
data MarketBar
  = -- | Values for one symbol and interval.
    MarketBar
      { barSymbol :: Text -- ^ Provider symbol identifying the instrument.
      , barOpen :: Scientific -- ^ Provider-reported opening price for the interval.
      , barHigh :: Scientific -- ^ Provider-reported high price for the interval.
      , barLow :: Scientific -- ^ Provider-reported low price for the interval.
      , barClose :: Scientific -- ^ Provider-reported closing price for the interval.
      , barVolume :: Scientific -- ^ Volume in shares for stocks or the base asset for crypto.
      , barTradeCount :: Maybe Integer -- ^ Number of reported trades.
      , barVwap :: Maybe Scientific -- ^ Volume-weighted average price for the interval.
      , barTime :: UTCTime -- ^ Start of this bar in UTC. RFC 3339, at most nine fractional digits.
      }
  deriving (Eq, Show)

instance FromJSON MarketBar where
  parseJSON = withObject "MarketBar" $ \o -> do
    count <- o .:! "n"
    vwap <- o .:! "vw"
    when (maybe False (< 0) count) $ fail "negative trade count"
    when (maybe False (< 0) vwap) $ fail "negative volume-weighted price"
    MarketBar <$> eventSymbol o <*> nonNegative o "o" <*> nonNegative o "h"
      <*> nonNegative o "l" <*> nonNegative o "c" <*> nonNegative o "v"
      <*> pure count <*> pure vwap <*> timestamp o

-- | Original and corrected trade details. Use both identities to reconcile a prior print.
-- Event symbols must be nonempty and cannot contain whitespace, controls
-- or commas or equal the wildcard. Optional fields reject explicit null.
-- Negative sizes or prices reject the batch.
data StockCorrection
  = -- | Link the original and revised execution details.
    StockCorrection
      { correctionSymbol :: Text -- ^ Provider symbol identifying the instrument.
      , correctionOriginalId :: Integer -- ^ Original trade identifier.
      , correctionOriginalPrice :: Scientific -- ^ Reported price for this instrument.
      , correctionOriginalSize :: Integer -- ^ Quantity in shares.
      , correctionOriginalConditions :: [Text] -- ^ Condition codes supplied with the observation.
      , correctionCorrectedId :: Integer -- ^ Revised trade identifier.
      , correctionCorrectedPrice :: Scientific -- ^ Reported price for this instrument.
      , correctionCorrectedSize :: Integer -- ^ Quantity in shares.
      , correctionCorrectedConditions :: [Text] -- ^ Condition codes supplied with the observation.
      , correctionTime :: UTCTime -- ^ UTC timestamp of the observation. RFC 3339, at most nine fractional digits.
      , correctionExchange :: Maybe Text -- ^ Exchange or venue associated with the observation.
      , correctionTape :: Maybe Text -- ^ Reporting tape code.
      }
  deriving (Eq, Show)

instance FromJSON StockCorrection where
  parseJSON = withObject "StockCorrection" $ \o ->
    StockCorrection <$> eventSymbol o <*> o .: "oi" <*> nonNegative o "op"
      <*> nonNegative o "os" <*> o .: "oc" <*> o .: "ci"
      <*> nonNegative o "cp" <*> nonNegative o "cs" <*> o .: "cc"
      <*> timestamp o <*> o .:! "x" <*> o .:! "z"

-- | Automatic with stock trades. The action is @C@ for cancellation
-- or @E@ for a trade error.
-- Event symbols must be nonempty and cannot contain whitespace, controls
-- or commas or equal the wildcard. Optional fields reject explicit null.
-- Negative sizes or prices reject the batch.
-- Any action other than @C@ or @E@ rejects the entire typed batch.
data StockCancelError
  = -- | Identify the trade affected by the cancel or error code.
    StockCancelError
      { cancelSymbol :: Text -- ^ Provider symbol identifying the instrument.
      , cancelTradeId :: Integer -- ^ Execution identifier assigned by the provider or venue.
      , cancelPrice :: Scientific -- ^ Reported price for this instrument.
      , cancelSize :: Integer -- ^ Quantity in shares.
      , cancelAction :: Text -- ^ Provider code for a canceled or erroneous trade.
      , cancelTime :: UTCTime -- ^ UTC timestamp of the observation. RFC 3339, at most nine fractional digits.
      , cancelExchange :: Maybe Text -- ^ Exchange or venue associated with the observation.
      , cancelTape :: Maybe Text -- ^ Reporting tape code.
      }
  deriving (Eq, Show)

instance FromJSON StockCancelError where
  parseJSON = withObject "StockCancelError" $ \o -> do
    action <- o .: "a"
    unless (action == "C" || action == "E") $ fail "unknown trade cancel/error action"
    StockCancelError <$> eventSymbol o <*> o .: "i"
      <*> nonNegative o "p" <*> nonNegative o "s" <*> pure action
      <*> timestamp o <*> o .:! "x" <*> o .:! "z"

-- | Trading status and reason codes with the accompanying provider text.
-- Event symbols must be nonempty and cannot contain whitespace, controls
-- or commas or equal the wildcard. Optional fields reject explicit null.
data StockStatus
  = -- | Status and reason from the trading venue.
    StockStatus
      { statusSymbol :: Text -- ^ Provider symbol identifying the instrument.
      , statusCode :: Text -- ^ Trading status code.
      , statusMessage :: Maybe Text -- ^ Text describing the trading status.
      , statusReasonCode :: Maybe Text -- ^ Provider code explaining the status.
      , statusReasonMessage :: Maybe Text -- ^ Text explaining the reason for the status.
      , statusTime :: UTCTime -- ^ UTC timestamp of the observation. RFC 3339, at most nine fractional digits.
      , statusTape :: Maybe Text -- ^ Reporting tape code.
      }
  deriving (Eq, Show)

instance FromJSON StockStatus where
  parseJSON = withObject "StockStatus" $ \o ->
    StockStatus <$> eventSymbol o <*> o .: "sc" <*> o .:! "sm"
      <*> o .:! "rc" <*> o .:! "rm" <*> timestamp o
      <*> o .:! "z"

-- | Limit-up and limit-down price bands at the reported UTC instant.
-- Event symbols must be nonempty and cannot contain whitespace, controls
-- or commas or equal the wildcard. Optional fields reject explicit null.
-- Negative prices reject the batch.
data StockLuld
  = -- | Published price limits and indicator.
    StockLuld
      { luldSymbol :: Text -- ^ Provider symbol identifying the instrument.
      , luldUpper :: Scientific -- ^ Upper price band.
      , luldLower :: Scientific -- ^ Lower price band.
      , luldIndicator :: Text -- ^ Price band indicator from the provider.
      , luldTime :: UTCTime -- ^ UTC timestamp of the observation. RFC 3339, at most nine fractional digits.
      , luldTape :: Maybe Text -- ^ Reporting tape code.
      }
  deriving (Eq, Show)

instance FromJSON StockLuld where
  parseJSON = withObject "StockLuld" $ \o ->
    StockLuld <$> eventSymbol o <*> nonNegative o "u" <*> nonNegative o "d"
      <*> o .: "i" <*> timestamp o <*> o .:! "z"

-- | An explicit stock order imbalance, independent of trading status.
-- Event symbols must be nonempty and cannot contain whitespace, controls
-- or commas or equal the wildcard.
-- Negative prices reject the batch.
data StockImbalance
  = -- | Reported imbalance price and tape.
    StockImbalance
      { imbalanceSymbol :: Text -- ^ Provider symbol identifying the instrument.
      , imbalancePrice :: Scientific -- ^ Reported price for this instrument.
      , imbalanceTape :: Text -- ^ Reporting tape code.
      , imbalanceTime :: UTCTime -- ^ UTC timestamp of the observation. RFC 3339, at most nine fractional digits.
      }
  deriving (Eq, Show)

instance FromJSON StockImbalance where
  parseJSON = withObject "StockImbalance" $ \o ->
    StockImbalance <$> eventSymbol o <*> nonNegative o "p" <*> o .: "z" <*> timestamp o

-- | A contract trade always quotes the YES price, even for a NO taker.
-- Unlike REST, the stream decoder requires a numeric YES price
-- strictly between zero and one and a positive size in contracts.
-- Stream messages omit the currency. Match exchange and symbol in the contract
-- catalog and use its @currency@ field to interpret prices.
-- The inbound symbol check accepts lowercase. Preserve the exact case
-- when matching an event to the contract catalog.
data KalshiTrade
  = -- | Contract execution priced in YES terms.
    KalshiTrade
      { kalshiTradeSymbol :: Text -- ^ Provider symbol identifying the instrument.
      , kalshiTradeTime :: UTCTime -- ^ UTC timestamp of the observation. RFC 3339, at most nine fractional digits.
      , kalshiTradeExchange :: Exchange -- ^ Exchange or venue associated with the observation.
      , kalshiYesPrice :: Scientific -- ^ Execution price in YES terms.
      , kalshiTradeSize :: Scientific -- ^ Quantity executed in contracts.
      , kalshiTakerSide :: TakerSide -- ^ Side that took liquidity.
      }
  deriving (Eq, Show)

instance FromJSON KalshiTrade where
  parseJSON = withObject "KalshiTrade" $ \o -> do
    price <- o .: "p"
    size <- o .: "s"
    when (price <= 0 || price >= 1 || size <= 0) $ fail "invalid contract trade"
    KalshiTrade <$> eventSymbol o <*> timestamp o <*> o .: "x"
      <*> pure price <*> pure size <*> o .: "tks"

-- | Stream levels require nonnegative numbers. The price must be
-- below one. Price and contract size must either both be zero (absent)
-- or both be positive. Never infer the opposite level.
data OutcomeLevel
  = -- | Price and quantity for one outcome and side.
    OutcomeLevel
      { outcomePrice :: Scientific -- ^ Reported price for this instrument.
      , outcomeSize :: Scientific -- ^ Quantity in contracts.
      }
  deriving (Eq, Show)

outcome :: Object -> Key -> Key -> Parser OutcomeLevel
outcome o priceKey sizeKey = do
  price <- nonNegative o priceKey
  size <- nonNegative o sizeKey
  when (price >= 1 || (price == 0) /= (size == 0)) $ fail "invalid contract quote level"
  pure (OutcomeLevel price size)

-- | Full top of book. Symbols are opaque, case-sensitive identifiers.
-- For binary contracts the provider describes each populated ask as
-- one minus the opposite bid with the same size. This decoder checks
-- no cross-side equations. Keep missing levels distinct from real quotes.
-- Match exchange and symbol to find the catalog currency.
-- All four price and size pairs are required. Missing fields fail.
-- An absent order is encoded as a present zero price and zero size.
data KalshiQuote
  = -- | Separate bids and asks for YES and NO.
    KalshiQuote
      { kalshiQuoteSymbol :: Text -- ^ Provider symbol identifying the instrument.
      , kalshiQuoteTime :: UTCTime -- ^ UTC timestamp of the observation. RFC 3339, at most nine fractional digits.
      , kalshiQuoteExchange :: Exchange -- ^ Exchange or venue associated with the observation.
      , kalshiYesBid :: OutcomeLevel -- ^ Bid for the YES outcome.
      , kalshiYesAsk :: OutcomeLevel -- ^ Offer for the YES outcome.
      , kalshiNoBid :: OutcomeLevel -- ^ Bid for the NO outcome.
      , kalshiNoAsk :: OutcomeLevel -- ^ Offer for the NO outcome.
      }
  deriving (Eq, Show)

instance FromJSON KalshiQuote where
  parseJSON = withObject "KalshiQuote" $ \o ->
    KalshiQuote <$> eventSymbol o <*> timestamp o <*> o .: "x"
      <*> outcome o "ybp" "ybs" <*> outcome o "yap" "yas"
      <*> outcome o "nbp" "nbs" <*> outcome o "nap" "nas"

-- | One crypto price level. A zero size removes the level in an update.
data BookLevel
  = -- | Price and quantity at one level.
    BookLevel
      { levelPrice :: Scientific -- ^ Price of this level in the quote currency.
      , levelSize :: Scientific -- ^ Quantity available at this price.
      }
  deriving (Eq, Show)

-- | Reject negative prices and sizes. A zero size can remove a price level.
instance FromJSON BookLevel where
  parseJSON = withObject "BookLevel" $ \o ->
    BookLevel <$> nonNegative o "p" <*> nonNegative o "s"

-- | Zero size is a deletion. Negative size is not interpreted as a delete.
levelDeletes :: BookLevel -> Bool
levelDeletes level = levelSize level == 0

-- | Snapshot or incremental order book update. Apply in delivery order with 'applyOrderbook'.
-- Negative prices or sizes fail streaming decoding. The reset flag may be
-- omitted but explicit null fails.
data CryptoOrderbook
  = -- | Apply changes to the named pair, resetting when indicated.
    CryptoOrderbook
      { orderbookSymbol :: Text -- ^ Provider symbol identifying the instrument.
      , orderbookTime :: UTCTime -- ^ UTC timestamp of the observation. RFC 3339, at most nine fractional digits.
      , orderbookBids :: [BookLevel] -- ^ Changes to buy levels.
      , orderbookAsks :: [BookLevel] -- ^ Changes to sell levels.
      , orderbookReset :: Maybe Bool -- ^ Whether to discard the old book before applying these levels.
      }
  deriving (Eq, Show)

instance FromJSON CryptoOrderbook where
  parseJSON = withObject "CryptoOrderbook" $ \o ->
    CryptoOrderbook <$> eventSymbol o <*> timestamp o
      <*> o .: "b" <*> o .: "a" <*> o .:! "r"

-- | One symbol on one crypto feed. Discard the book on a gap.
data Orderbook = Orderbook
  { bookSymbol :: Text -- ^ Pair whose book is being maintained.
  , bookBids :: Map Scientific Scientific -- ^ Buy levels keyed or listed by price.
  , bookAsks :: Map Scientific Scientific -- ^ Sell levels keyed or listed by price.
  } deriving (Eq, Show)

-- | Start with 'Nothing' and wait for a reset. Apply in wire order.
-- A positive quantity replaces the previous quantity at that price. Zero
-- deletes it. A negative price or quantity, or a symbol different from
-- the previous book, returns 'Left' even on reset. Without a previous book,
-- only an explicit reset can start one.
-- After a disconnect or @PossibleGap@ discard the old book and wait
-- for an explicit reset. A same-symbol delta can otherwise be applied to
-- stale levels. The session does not track the book or check freshness.
-- Also clear the book when the subscription is removed. A reset that
-- arrives before acknowledgement can be classified as unsolicited. If
-- discarded, subsequent matched deltas cannot rebuild the book. Wait for
-- another reset or explicitly resubscribe. Never reuse pre-removal levels.
-- Reapplying identical intent can produce no command. Unsubscribe the symbol
-- from order books, await confirmed removal, resubscribe and wait for
-- the new snapshot, or reconnect. Clearing a local book sends no command.
-- If a replacement reset is also early and discarded, keep the book
-- uninitialized and surface the gap rather than applying a delta.
-- With a wildcard subscription, removing one named pair leaves it
-- covered. Remove the wildcard itself and await confirmation before
-- restoring it or adding explicit pairs. Invalidate all affected books.
-- To stage an early reset, confirm any required removal first, then
-- send the addition covering this pair. Only then buffer its reset and
-- following deltas in order, separately by connection, feed and pair.
-- Limit time, bytes and event count. Promote only if the acknowledgement
-- for the addition confirms coverage of this pair with unchanged intent.
-- Discard staging and report a gap on uncertain attribution, overflow,
-- invalid data, mismatch, refusal, intent change or disconnect.
applyOrderbook :: Maybe Orderbook -> CryptoOrderbook -> Either Text Orderbook
applyOrderbook previous update = do
  let symbol = orderbookSymbol update
      invalid level = levelSize level < 0 || levelPrice level < 0
  when (any invalid (orderbookBids update) || any invalid (orderbookAsks update)) $
    Left "negative order book level"
  when (maybe False ((/= symbol) . bookSymbol) previous) $ Left "order book symbol mismatch"
  book <- if orderbookReset update == Just True
    then Right (Orderbook symbol Map.empty Map.empty)
    else maybe (Left "order book needs a fresh reset") Right previous
  pure $ Orderbook symbol
    (foldl' apply (bookBids book) (orderbookBids update))
    (foldl' apply (bookAsks book) (orderbookAsks update))
  where
    apply levels level
      | levelDeletes level = Map.delete (levelPrice level) levels
      | otherwise = Map.insert (levelPrice level) (levelSize level) levels

-- | Decode a JSON frame into typed data without touching network transport.
-- Options use MsgPack-only frames and must be handled by their own decoder.
-- JSON errors and the batch failures of 'decodeTypedMessages' return
-- 'Left' without retaining a successful prefix.
-- Use @decodeNewsFrame@ or @decodeNewsMessages@ from "Alpaca.Streaming.News"
-- for news articles. Here 'StreamNews' data tags pass through as unknown
-- events without validating article fields.
decodeTypedFrame
  :: StreamFeed -> ByteString.ByteString -> Either String [TypedStreamEvent]
decodeTypedFrame feed bytes
  | isOptionFeed feed = Left "options streaming requires MsgPack binary frames"
  | otherwise = decodeJsonFrame bytes >>= decodeTypedMessages feed

-- | Also accepts the already-decoded envelope from MarketData.
-- Option feeds fail here. Each data item must be an object with a text
-- @T@ matching its envelope. Malformed known rows or bad envelopes fail
-- the whole batch. Unknown matching tags retain their original payload.
-- Control messages pass through without session sequencing checks.
-- This entry point trusts the syntax of an already decoded tag. Even
-- an empty matching tag can pass as unknown. Use the frame decoder to
-- validate tag syntax on untrusted bytes.
-- Use @decodeNewsFrame@ or @decodeNewsMessages@ from "Alpaca.Streaming.News"
-- for news articles. Here 'StreamNews' data tags pass through as unknown
-- events without validating article fields.
decodeTypedMessages :: StreamFeed -> [StreamMessage] -> Either String [TypedStreamEvent]
decodeTypedMessages feed
  | isOptionFeed feed = const $ Left "options streaming requires MsgPack binary frames"
  | otherwise = traverse (typedEvent feed)

typedEvent :: StreamFeed -> StreamMessage -> Either String TypedStreamEvent
typedEvent feed message = case message of
  StreamData tag value -> do
    actualTag <- parseEither (withObject "StreamData" (.: "T")) value
    if tag /= actualTag
      then Left "stream envelope type does not match the JSON T field"
      else route tag value
  other -> Right (MarketControl other)
  where
    route tag value
      | feed == StreamKalshi && tag == "t" = typed KalshiTradeEvent value
      | feed == StreamKalshi && tag == "q" = typed KalshiQuoteEvent value
      | isStockStream feed = stockEvent tag value
      | isCryptoFeed feed = cryptoEvent tag value
      | otherwise = Right (UnknownMarketEvent tag value)

stockEvent :: Text -> Value -> Either String TypedStreamEvent
stockEvent tag value = case tag of
  "t" -> typed StockTradeEvent value
  "q" -> typed StockQuoteEvent value
  "b" -> stockBar MinuteBar value
  "d" -> stockBar DailyBar value
  "u" -> stockBar UpdatedBar value
  "c" -> typed StockCorrectionEvent value
  "x" -> typed StockCancelErrorEvent value
  "s" -> typed StockStatusEvent value
  "l" -> typed StockLuldEvent value
  "i" -> typed StockImbalanceEvent value
  _ -> Right (UnknownMarketEvent tag value)

stockBar :: BarKind -> Value -> Either String TypedStreamEvent
stockBar kind value = do
  bar <- parseEither parseJSON value
  unless (isInteger (barVolume bar)) $ Left "fractional stock volume"
  pure (MarketDataEvent (StockBarEvent kind bar) value)

cryptoEvent :: Text -> Value -> Either String TypedStreamEvent
cryptoEvent tag value = case tag of
  "t" -> typed CryptoTradeEvent value
  "q" -> typed CryptoQuoteEvent value
  "b" -> typed (CryptoBarEvent MinuteBar) value
  "d" -> typed (CryptoBarEvent DailyBar) value
  "u" -> typed (CryptoBarEvent UpdatedBar) value
  "o" -> typed CryptoOrderbookEvent value
  _ -> Right (UnknownMarketEvent tag value)

typed :: FromJSON a => (a -> MarketPayload) -> Value -> Either String TypedStreamEvent
typed constructor value =
  (\result -> MarketDataEvent (constructor result) value) <$> parseEither parseJSON value

isCryptoFeed :: StreamFeed -> Bool
isCryptoFeed feed = case feed of
  CryptoUs -> True
  CryptoUs1 -> True
  CryptoEu1 -> True
  _ -> False

isOptionFeed :: StreamFeed -> Bool
isOptionFeed OptionOpra = True
isOptionFeed OptionIndicative = True
isOptionFeed _ = False
