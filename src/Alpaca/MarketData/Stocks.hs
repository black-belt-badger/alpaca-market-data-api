{-# LANGUAGE OverloadedStrings #-}

-- | Pure US v2 stock GETs. Paths are lists of unescaped segments. Encode
-- each segment and query value once in the transport. Use 'stockBarsWith',
-- 'stockTradesWith' and 'stockQuotesWith' for the complete history schema.
-- See the <https://github.com/black-belt-badger/alpaca-market-data-api/blob/7dc1c3338dc5e3e915bbec9d12b8ddf15122e430/examples/offline-consumer/app/Main.hs offline walkthrough>.
module Alpaca.MarketData.Stocks
  ( -- * Historical requests
    StockRequest, StockHistory (..), defaultStockHistory, StockBound (..), AsOf (..)
  , StockFeed (..), StockAdjustment (..), nextStockPage
  , stockAuctions, stockBarsWith, stockTradesWith, stockQuotesWith
  , stockAuctionSingle, stockBarSingle, stockTradeSingle, stockQuoteSingle
    -- * Latest values and snapshots
  , LatestOptions (..), defaultLatestOptions, LatestFeed (..)
  , stockLatestBars, stockLatestTrades, stockLatestQuotes, stockSnapshots
  , stockLatestBarSingle, stockLatestTradeSingle, stockLatestQuoteSingle
  , stockSnapshotSingle
    -- * Code lookups
  , TickType (..), Tape (..), stockMetaConditions, stockMetaExchanges
    -- * Responses
  , module Alpaca.MarketData.Stocks.Responses
    -- * Original multi-asset page interface
  , stockBars, stockTrades, stockQuotes
  ) where

import Control.Monad (when)
import Data.Char (isAsciiUpper, isControl)
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time (Day, UTCTime (..))
import Alpaca.Endpoint (Endpoint (..), Method (GET), RequestBody (NoBody),
                       ResponseSpec (JsonResponse))
import Alpaca.MarketData.Common
import Alpaca.MarketData.Stocks.Responses
import Alpaca.MarketData.Time (dayText, timeText)
import Alpaca.Models (PageToken (..))

-- | Historical feed selectors. Basic includes real-time 'Iex'. Use sufficiently
-- old intervals for 'Sip' (at least 15 minutes). For delayed 'Boats' history
-- confirm overnight access and end at least 15 minutes ago. 'Otc' requires a special
-- broker partner subscription. Access to 'Bruce' remains unverified. Builders cannot determine account entitlements.
data StockFeed
  = Sip -- ^ Consolidated US equities feed. Current data requires entitlement.
  | Iex -- ^ One exchange, available on Basic.
  | Otc -- ^ OTC feed for eligible broker partners.
  | Boats -- ^ Blue Ocean ATS feed. Current access requires entitlement.
  | Bruce -- ^ Bruce ATS selector. Access is unverified.
  deriving (Eq, Show)

-- | 'Latest' selects a raw feed. Current SIP and BOATS require entitlement.
-- 'DelayedSip' and the derived 'Overnight' are separate latest feed choices.
data LatestFeed
  = Latest StockFeed -- ^ Request the selected underlying stock feed.
  | DelayedSip -- ^ Consolidated data delayed by 15 minutes.
  | Overnight -- ^ Derived overnight feed, distinct from direct BOATS.
  deriving (Eq, Show)

-- | Select price and volume adjustments for historical bars.
data StockAdjustment
  = Raw -- ^ Leave prices and volume unadjusted.
  | Split -- ^ Adjust price and volume for forward and reverse splits.
  | Dividend -- ^ Adjust prices for cash dividends.
  | SpinOff -- ^ Adjust prices for spin-offs.
  | All -- ^ Apply split, dividend and spin-off adjustments.
  deriving (Eq, Show)

-- | Inclusive date or UTC timestamp. Dates stay date-only on the wire.
-- For local range validation a date compares as midnight UTC.
-- These request builders reject years outside 0000–9999 and invalid
-- UTC times of day. A leap second is allowed only at the end of a UTC
-- month. Its placement is checked without consulting a leap-second list.
-- An offset in a response can normalize outside this year range.
-- Check for a rejected bound even when reusing a decoded time.
data StockBound
  = OnDate Day -- ^ Supply a calendar date without a time component.
  | AtTime UTCTime -- ^ Supply a UTC timestamp.
  deriving (Eq, Show)

-- | Resolve a renamed symbol at a particular date (default today) or
-- send @asof=-@ to disable mapping. When a window spans a rename,
-- earlier names may be grouped under the requested ticker. A symbol
-- unknown on the as-of date falls back to lookup by name alone.
-- A stock rename still requires subscribing to the new ticker. Historical
-- mapping can lag the change. Verify coverage before closing a gap.
data AsOf
  = AsOf Day -- ^ Resolve a symbol as of this date.
  | NoMapping -- ^ Disable symbol mapping.
  deriving (Eq, Show)

-- | Filters common to history requests. The page size (1–10,000) applies
-- across symbols. An omitted feed uses the server default. Set it explicitly
-- for reproducible requests. For historical bars the default start is the
-- beginning of the current day and the default end is now. Without real-time
-- access the end defaults to 15 minutes ago and the default start must also
-- be at least that old. Use explicit bounds to keep the window fixed.
-- Request an ISO 4217 currency. Local validation checks syntax only.
-- The documented sort default is ascending. On symbol-first routes, time
-- order applies within each symbol.
data StockHistory
  = -- | Apply the same stock filters to each continuation request.
    StockHistory
      { stockStart :: Maybe StockBound -- ^ Lower bound of the requested time range.
      , stockEnd :: Maybe StockBound -- ^ Upper bound of the requested time range.
      , stockLimit :: Maybe Int -- ^ Page size across all symbols, 1–10,000 (default 1,000).
      , stockSort :: Maybe Sort -- ^ Requested result ordering. Omission leaves the default to the service.
      , stockPageToken :: Maybe PageToken -- ^ Cursor from the preceding stock response.
      , stockAsOf :: Maybe AsOf -- ^ Mapping date (default today). A rename can return older rows under the requested ticker.
      , stockFeed :: Maybe StockFeed -- ^ Choose explicitly. The schema default is SIP but the FAQ describes account-based selection.
      , stockCurrency :: Maybe Text -- ^ Default USD. Exactly three uppercase ASCII letters. Provider support is unchecked.
      }
  deriving (Eq, Show)

-- | Omit all optional history parameters.
defaultStockHistory :: StockHistory
defaultStockHistory = StockHistory Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing

-- | Supply the decoded 'pageToken' or 'singlePageToken', including on an
-- empty page. Keep symbols, timeframe and adjustments fixed. The caller
-- controls the page budget and checks for repeated tokens. A manually
-- supplied empty cursor also stops. The typed page decoder rejects it.
-- Import "Alpaca.MarketData.Stocks", @Timeframe@ from "Alpaca.MarketData.Common"
-- and @Text@ from "Data.Text". Pass the original symbols, filters (including
-- the feed), timeframe and adjustments. 'Nothing' ends the walk, while
-- @Just (Left reason)@ reports a request validation error.
--
-- @
-- resumeStockBars :: [Text] -> StockHistory -> Timeframe -> [StockAdjustment]
--                 -> StockPage StockBar -> Maybe (StockRequest (StockPage StockBar))
-- resumeStockBars symbols query frame adjustments page = do
--   next <- nextStockPage (pageToken page) query
--   pure (stockBarsWith symbols next frame adjustments)
-- @
-- Set the mapping date with @AsOf day@ or choose @NoMapping@ before
-- the first request. Leaving it unset can change the mapping at midnight
-- even though the continuation preserves the original query fields.
nextStockPage :: Maybe PageToken -> StockHistory -> Maybe StockHistory
nextStockPage (Just token) query | not (Text.null (unPageToken token)) =
  Just query { stockPageToken = Just token }
nextStockPage _ _ = Nothing

-- | Optional feed and three-letter price currency for latest values and snapshots.
-- The schema defaults to SIP for unlimited subscriptions and IEX
-- otherwise. Set the feed explicitly to avoid account-dependent results.
data LatestOptions
  = -- | Select the feed and currency for current observations.
    LatestOptions
      { latestFeed :: Maybe LatestFeed -- ^ Source for the latest observations. Access depends on entitlement.
      , latestCurrency :: Maybe Text -- ^ Default USD. Exactly three uppercase ASCII letters. Provider support is unchecked.
      }
  deriving (Eq, Show)

-- | Use account-dependent feed selection and the default currency.
defaultLatestOptions :: LatestOptions
defaultLatestOptions = LatestOptions Nothing Nothing

-- | Condition codes have different meanings for trades and quotes.
data TickType
  = TradeTick -- ^ Look up stock trade condition codes.
  | QuoteTick -- ^ Look up stock quote condition codes.
  deriving (Eq, Show)

-- | Condition lookups accept only these three tapes. Response tape codes
-- also include overnight and OTC, and are preserved as text.
data Tape
  = TapeA -- ^ Use tape A for the condition dictionary.
  | TapeB -- ^ Use tape B for the condition dictionary.
  | TapeC -- ^ Use tape C for the condition dictionary.
  deriving (Eq, Show)

-- | Invalid parameters are reported before a request can be sent.
-- Symbol requests return 'Left' for no symbols, empty symbols, commas,
-- whitespace or control characters. A single-symbol path also rejects
-- @.@ and @..@. History checks ordered bounds, page size and nonempty
-- cursors. See t'StockHistory' for currency and time rules.
type StockRequest a = Either Text (Endpoint () a)
type Parameters = [(Text, Text)]

-- | Auctions only allow SIP. Omission selects the SIP default.
stockAuctions :: [Text] -> StockHistory -> StockRequest (StockPage DailyAuctions)
stockAuctions symbols = history (Multi symbols) Auctions

-- | An empty list omits the adjustment key (default @raw@). Multiple
-- adjustments use a single comma-separated value.
stockBarsWith :: [Text] -> StockHistory -> Timeframe -> [StockAdjustment]
              -> StockRequest (StockPage StockBar)
stockBarsWith symbols query frame adjustments =
  history (Multi symbols) (Bars frame adjustments) query

-- | Historical prints grouped by symbol, including corrections and cancellations.
stockTradesWith :: [Text] -> StockHistory -> StockRequest (StockPage StockTrade)
stockTradesWith symbols = history (Multi symbols) Trades

-- | Historical best bids and asks grouped by symbol.
stockQuotesWith :: [Text] -> StockHistory -> StockRequest (StockPage StockQuote)
stockQuotesWith symbols = history (Multi symbols) Quotes

-- | Opening and closing auctions for one symbol. Only SIP is supported.
stockAuctionSingle :: Text -> StockHistory -> StockRequest (SingleStockPage DailyAuctions)
stockAuctionSingle symbol = history (Single symbol) Auctions

-- | Historical aggregates for one symbol. Adjustments follow 'stockBarsWith'.
stockBarSingle :: Text -> StockHistory -> Timeframe -> [StockAdjustment]
               -> StockRequest (SingleStockPage StockBar)
stockBarSingle symbol query frame adjustments =
  history (Single symbol) (Bars frame adjustments) query

-- | Historical trades for one symbol, including any trade updates.
stockTradeSingle :: Text -> StockHistory -> StockRequest (SingleStockPage StockTrade)
stockTradeSingle symbol = history (Single symbol) Trades

-- | Historical best bids and asks for one symbol.
stockQuoteSingle :: Text -> StockHistory -> StockRequest (SingleStockPage StockQuote)
stockQuoteSingle symbol = history (Single symbol) Quotes

-- | Most recent minute bar for each available symbol.
stockLatestBars :: [Text] -> LatestOptions -> StockRequest (LatestStocks StockBar)
stockLatestBars symbols = latest (Multi symbols) ["bars","latest"]

-- | Latest trades exclude prints that do not update bar prices, such as odd lots.
stockLatestTrades :: [Text] -> LatestOptions -> StockRequest (LatestStocks StockTrade)
stockLatestTrades symbols = latest (Multi symbols) ["trades","latest"]

-- | Most recent best bids and asks for the available symbols.
stockLatestQuotes :: [Text] -> LatestOptions -> StockRequest (LatestStocks StockQuote)
stockLatestQuotes symbols = latest (Multi symbols) ["quotes","latest"]

-- | Latest ticks and bars in a map keyed directly by symbol.
stockSnapshots :: [Text] -> LatestOptions -> StockRequest StockSnapshots
stockSnapshots symbols = latest (Multi symbols) ["snapshots"]

-- | Most recent minute bar for one symbol.
stockLatestBarSingle :: Text -> LatestOptions -> StockRequest (LatestStock StockBar)
stockLatestBarSingle symbol = latest (Single symbol) ["bars","latest"]

-- | Most recent eligible trade for one symbol. See 'stockLatestTrades'.
stockLatestTradeSingle :: Text -> LatestOptions -> StockRequest (LatestStock StockTrade)
stockLatestTradeSingle symbol = latest (Single symbol) ["trades","latest"]

-- | Most recent best bid and ask for one symbol.
stockLatestQuoteSingle :: Text -> LatestOptions -> StockRequest (LatestStock StockQuote)
stockLatestQuoteSingle symbol = latest (Single symbol) ["quotes","latest"]

-- | One flat snapshot with optional tick and bar components.
stockSnapshotSingle :: Text -> LatestOptions -> StockRequest StockSnapshot
stockSnapshotSingle symbol = latest (Single symbol) ["snapshot"]

-- | Look up condition code descriptions for a specific tick type and tape.
stockMetaConditions :: TickType -> Tape -> Endpoint () StockConditions
stockMetaConditions tick tape =
  get ["meta","conditions",tickText] [("tape",tapeText)]
  where
    tickText = case tick of
      TradeTick -> "trade"
      QuoteTick -> "quote"
    tapeText = case tape of
      TapeA -> "A"
      TapeB -> "B"
      TapeC -> "C"

-- | A code can refer to different venues on different feeds. Default is SIP.
stockMetaExchanges :: Maybe LatestFeed -> Endpoint () StockExchanges
stockMetaExchanges feed = get ["meta","exchanges"] (optional "feed" (latestFeedText <$> feed))

-- | Original bars interface with 'nextMarketPage' pagination. For date-only
-- bounds, mapping, currency and strict stock rows, use 'stockBarsWith'.
stockBars :: MarketQuery -> Timeframe -> [StockAdjustment] -> Maybe StockFeed
          -> StockRequest BarsPage
stockBars query frame adjustments feed =
  history (Multi (marketSymbols query)) (Bars frame adjustments) (fromMarket query feed)

-- | Original trades interface. Use 'stockTradesWith' for reporting facilities
-- and corrections as well as the additional query filters.
stockTrades :: MarketQuery -> Maybe StockFeed -> StockRequest TradesPage
stockTrades query feed = history (Multi (marketSymbols query)) Trades (fromMarket query feed)

-- | Original quotes interface. See also 'stockQuotesWith'.
-- Legacy sizes retain the wire numbers. Historical stock quotes use
-- round lots before 3 November 2025 and shares from that date.
stockQuotes :: MarketQuery -> Maybe StockFeed -> StockRequest QuotesPage
stockQuotes query feed = history (Multi (marketSymbols query)) Quotes (fromMarket query feed)

fromMarket :: MarketQuery -> Maybe StockFeed -> StockHistory
fromMarket q feed = defaultStockHistory
  { stockStart = AtTime <$> marketStart q, stockEnd = AtTime <$> marketEnd q
  , stockLimit = marketLimit q, stockSort = marketSort q
  , stockPageToken = marketPageToken q, stockFeed = feed }

data Selection = Single Text | Multi [Text]
data HistoryKind = Bars Timeframe [StockAdjustment] | Trades | Quotes | Auctions

get :: [Text] -> Parameters -> Endpoint () a
get suffix params = Endpoint GET (["v2","stocks"] ++ suffix) params NoBody (JsonResponse 200)

-- Use the shared history constraints even when the symbol goes in the
-- path. Convert dates only for ordering, never for the wire representation.
selectionParts :: Selection -> StockHistory -> Either Text ([Text], Parameters)
selectionParts selection q = do
  let symbols = case selection of
        Single s -> [s]
        Multi ss -> ss
      instant (OnDate d) = UTCTime d 0
      instant (AtTime t) = t
  validateMarketQuery Nothing $ MarketQuery symbols
    (instant <$> stockStart q) (instant <$> stockEnd q)
    (stockLimit q) (stockSort q) (stockPageToken q)
  when (any (Text.any isControl) symbols) $ Left "invalid control character in symbol"
  case selection of
    Single s | s == "." || s == ".." -> Left "invalid symbol path segment"
             | otherwise -> Right ([s], [])
    Multi ss -> Right ([], [("symbols", Text.intercalate "," ss)])

history :: Selection -> HistoryKind -> StockHistory -> StockRequest a
history selection kind q = do
  (path, symbols) <- selectionParts selection q
  start <- traverse boundText (stockStart q)
  end <- traverse boundText (stockEnd q)
  asof <- traverse asOfText (stockAsOf q)
  currency <- currencyParameters (stockCurrency q)
  (resource, extras) <- case kind of
    Bars frame adjustments -> do
      value <- timeframeText frame
      let modes = Text.intercalate "," (map adjustmentText adjustments)
      pure ("bars", ("timeframe",value) : [("adjustment",modes) | not (null adjustments)])
    Trades -> pure ("trades", [])
    Quotes -> pure ("quotes", [])
    Auctions -> do
      when (maybe False (/= Sip) (stockFeed q)) $ Left "auctions require SIP"
      pure ("auctions", [])
  pure $ get (path ++ [resource]) $
    symbols ++ optional "start" start ++ optional "end" end
    ++ optional "limit" (Text.pack . show <$> stockLimit q)
    ++ optional "sort" (sortText <$> stockSort q)
    ++ optional "page_token" (unPageToken <$> stockPageToken q)
    ++ extras ++ optional "asof" asof ++ optional "feed" (feedText <$> stockFeed q)
    ++ currency
  where
    sortText Asc = "asc"
    sortText Desc = "desc"
    asOfText NoMapping = Right "-"
    asOfText (AsOf d) = dayText d

latest :: Selection -> [Text] -> LatestOptions -> StockRequest a
latest selection suffix opts = do
  (path, symbols) <- selectionParts selection defaultStockHistory
  currency <- currencyParameters (latestCurrency opts)
  pure $ get (path ++ suffix) $
    symbols ++ optional "feed" (latestFeedText <$> latestFeed opts) ++ currency

boundText :: StockBound -> Either Text Text
boundText (OnDate d) = dayText d
boundText (AtTime t) = timeText t

currencyParameters :: Maybe Text -> Either Text Parameters
currencyParameters currency = do
  when (maybe False (\c -> Text.length c /= 3 || not (Text.all isAsciiUpper c)) currency) $
    Left "currency must be three uppercase ASCII letters"
  pure (optional "currency" currency)

optional :: Text -> Maybe Text -> Parameters
optional key = maybe [] (\value -> [(key,value)])

feedText :: StockFeed -> Text
feedText Sip = "sip"
feedText Iex = "iex"
feedText Otc = "otc"
feedText Boats = "boats"
feedText Bruce = "bruce"

latestFeedText :: LatestFeed -> Text
latestFeedText (Latest feed) = feedText feed
latestFeedText DelayedSip = "delayed_sip"
latestFeedText Overnight = "overnight"

adjustmentText :: StockAdjustment -> Text
adjustmentText Raw = "raw"
adjustmentText Split = "split"
adjustmentText Dividend = "dividend"
adjustmentText SpinOff = "spin-off"
adjustmentText All = "all"
