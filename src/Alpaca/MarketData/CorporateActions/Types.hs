{-# LANGUAGE OverloadedStrings #-}

-- | Shared payloads for "Alpaca.MarketData.CorporateActions" and
-- "Alpaca.Streaming.CorporateActions". The same action has numeric REST
-- amounts and decimal-string stream amounts. Use the low-level parsers
-- below only when the enclosing group or discriminator is already known.
module Alpaca.MarketData.CorporateActions.Types
  ( ActionId, actionIdText, parseActionId, ActionType (..), actionName, eventTypeText
  , Region (..), regionText, CorporateAction (..), ActionDetails (..)
  , Security (..), Allocation (..), PaymentDates (..), GainRates (..)
  , DividendType (..), LotteryType (..), parseRestAction, parseStreamAction
  ) where

import Control.Monad (unless)
import Data.Aeson (FromJSON (..), Value, withObject, withText, (.:), (.:!))
import qualified Data.Aeson.KeyMap as KM
import Data.Aeson.Types (Parser)
import Data.Char (isHexDigit)
import Data.Scientific (Scientific)
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time (Day)
import Alpaca.Decimal (Decimal)
import Alpaca.MarketData.Time (parseDayAt)

-- | UUID of the underlying action, stable across revisions.
newtype ActionId = ActionId Text deriving (Eq, Ord, Show)

-- | Render an action UUID for an ID lookup.
actionIdText :: ActionId -> Text
actionIdText (ActionId x) = x

-- | Require the hyphenated UUID wire format.
parseActionId :: Text -> Either Text ActionId
parseActionId x
  | map Text.length parts == [8,4,4,4,12] && all (Text.all isHexDigit) parts = Right (ActionId x)
  | otherwise = Left "invalid corporate action UUID"
  where parts = Text.splitOn "-" x

instance FromJSON ActionId where
  parseJSON = withText "ActionId" $ either (fail . Text.unpack) pure . parseActionId

-- | Supported action kinds for both REST and stream filters.
data ActionType
  = CapitalGainsDistributionType | CashDividendType | CashMergerType
  | ForwardSplitType | NameChangeType | PartialCallType | RedemptionType
  | ReorganizationType | ReverseSplitType | RightsDistributionType | SpinOffType
  | StockAndCashMergerType | StockDividendType | StockMergerType
  | UnitSplitType | WorthlessRemovalType
  deriving (Bounded, Enum, Eq, Ord, Show)

-- | Singular REST filter value. Response groups append an @s@.
actionName :: ActionType -> Text
actionName kind = case kind of
  CapitalGainsDistributionType -> "capital_gains_distribution"
  CashDividendType -> "cash_dividend"
  CashMergerType -> "cash_merger"
  ForwardSplitType -> "forward_split"
  NameChangeType -> "name_change"
  PartialCallType -> "partial_call"
  RedemptionType -> "redemption"
  ReorganizationType -> "reorganization"
  ReverseSplitType -> "reverse_split"
  RightsDistributionType -> "rights_distribution"
  SpinOffType -> "spin_off"
  StockAndCashMergerType -> "stock_and_cash_merger"
  StockDividendType -> "stock_dividend"
  StockMergerType -> "stock_merger"
  UnitSplitType -> "unit_split"
  WorthlessRemovalType -> "worthless_removal"

-- | Stream discriminator and @type@ filter value. Partial calls have an
-- additional @equity_@ prefix on this service.
eventTypeText :: ActionType -> Text
eventTypeText kind = (if kind == PartialCallType then "equity_" else "")
  <> actionName kind <> "_corporateaction_event"

-- | Geographic filter. Omission defaults to US on REST and all regions on SSE.
data Region = US | NonUS | AllRegions deriving (Eq, Show)

-- | Common wire spelling for the REST and SSE region selectors.
regionText :: Region -> Text
regionText US = "us"
regionText NonUS = "non_us"
regionText AllRegions = "all"

-- | Identity, processing date, optional currency and variant-specific fields.
-- Empty currency and ISIN values are preserved verbatim.
data CorporateAction amount = CorporateAction
  { actionId :: ActionId
  , processDate :: Day
  , actionCurrency :: Maybe Text
  , actionDetails :: ActionDetails amount
  } deriving (Eq, Show)

-- | Security in a role such as acquirer, source or replacement. REST
-- can omit the CUSIP even on processed actions. An empty value remains
-- distinct from an absent one. Stream securities require the key.
data Security = Security
  { securitySymbol :: Text
  , securityCusip :: Maybe Text
  , securityIsin :: Maybe Text
  } deriving (Eq, Show)

-- | A reorganization can deliver several replacement securities.
data Allocation a = Allocation
  { replacement :: Security
  , replacementRate :: a
  , sourceRate :: a
  } deriving (Eq, Show)

-- | Optional record and payment dates on distributions and splits.
data PaymentDates = PaymentDates
  { recordDate :: Maybe Day
  , payableDate :: Maybe Day
  } deriving (Eq, Show)

-- | At least one leg is present. The combined case gives long then short.
data GainRates a = LongTerm a | ShortTerm a | Combined a a deriving (Eq, Show)

-- | Optional subtype for cash dividends.
data DividendType = Interest | ReturnOfCapital deriving (Eq, Show)
instance FromJSON DividendType where
  parseJSON = withText "DividendType" $ \x -> case x of
    "interest" -> pure Interest
    "return_of_capital" -> pure ReturnOfCapital
    _ -> fail "unknown dividend subtype"

-- | Drawing in which the partial call was allocated.
data LotteryType = Original | Supplemental deriving (Eq, Show)
instance FromJSON LotteryType where
  parseJSON = withText "LotteryType" $ \x -> case x of
    "original" -> pure Original
    "supplemental" -> pure Supplemental
    _ -> fail "unknown lottery type"

-- | Match on the constructor before accessing a variant's fields.
-- Amounts are 'Scientific' for REST and 'Decimal' for the stream.
-- An incomplete REST action can omit its ex-date or a CUSIP. The
-- corresponding required fields are checked on stream mutations.
data ActionDetails a
  = CapitalGainsDistribution
      { security :: Security, exDate :: Maybe Day, payments :: PaymentDates
      , gainRates :: GainRates a }
  | CashDividend
      { security :: Security, exDate :: Maybe Day, payments :: PaymentDates
      , rate :: a, special :: Bool, foreignIssuer :: Bool
      , dividendType :: Maybe DividendType
      , dueBillOn :: Maybe Day, dueBillOff :: Maybe Day }
  | CashMerger
      { acquiree :: Security, buyerSymbol :: Maybe Text, buyerCusip :: Maybe Text
      , buyerIsin :: Maybe Text, rate :: a, effectiveDate :: Day, payable :: Maybe Day }
  | ForwardSplit
      { security :: Security, exDate :: Maybe Day, payments :: PaymentDates
      , oldRate :: a, newRate :: a, dueBillRedemption :: Maybe Day }
  | NameChange { oldSecurity :: Security, newSecurity :: Security }
  | PartialCall
      { callSymbol :: Text, callCusip :: Maybe Text, callIsin :: Maybe Text
      , payments :: PaymentDates, callPrice :: Maybe a, dividendRate :: Maybe a
      , lotteryType :: Maybe LotteryType, lotteryDate :: Maybe Day
      , resultsPublicationDate :: Maybe Day }
  | Redemption { security :: Security, rate :: a, payable :: Maybe Day }
  | Reorganization
      { security :: Security, effectiveDate :: Day, payable :: Maybe Day
      , reorganizationCash :: Maybe a, stockMovements :: Maybe [Allocation a] }
  | ReverseSplit
      { oldSecurity :: Security, newSymbol :: Maybe Text, newCusip :: Maybe Text
      , newIsin :: Maybe Text, oldRate :: a, newRate :: a
      , exDate :: Maybe Day, payments :: PaymentDates }
  | RightsDistribution
      { sourceSecurity :: Security, newSecurity :: Security, rate :: a
      , exDate :: Maybe Day, rightsPayable :: Day, rightsRecord :: Maybe Day
      , expiration :: Maybe Day }
  | SpinOff
      { sourceSecurity :: Security, newSecurity :: Security, spinSourceRate :: a
      , newRate :: a, exDate :: Maybe Day, payments :: PaymentDates
      , dueBillRedemption :: Maybe Day }
  | StockAndCashMerger
      { acquirer :: Security, acquirerRate :: a, acquiree :: Security
      , acquireeRate :: a, cashRate :: a, effectiveDate :: Day, payable :: Maybe Day }
  | StockDividend
      { security :: Security, exDate :: Maybe Day, payments :: PaymentDates
      , rate :: a, additionalRate :: Maybe a }
  | StockMerger
      { acquirer :: Security, acquirerRate :: a, acquiree :: Security
      , acquireeRate :: a, effectiveDate :: Day, payable :: Maybe Day }
  | UnitSplit
      { oldSecurity :: Security, oldRate :: a, newSecurity :: Security, newRate :: a
      , alternateSecurity :: Security, alternateRate :: a
      , effectiveDate :: Day, payable :: Maybe Day }
  | WorthlessRemoval { security :: Security }
  deriving (Eq, Show)

data Source = Rest | Stream deriving Eq

-- | Decode one member of a REST group. REST permits missing CUSIPs
-- and ex-dates even for processed actions.
parseRestAction :: ActionType -> Value -> Parser (CorporateAction Scientific)
parseRestAction = parseAction Rest

-- | Decode the @ca@ object belonging to a known SSE discriminator.
-- Required stream fields must be present even on deletions.
parseStreamAction :: ActionType -> Value -> Parser (CorporateAction Decimal)
parseStreamAction = parseAction Stream

parseAction :: FromJSON a => Source -> ActionType -> Value -> Parser (CorporateAction a)
parseAction source kind = withObject "CorporateAction" $ \o -> do
  let day key = parseDayAt key o
      optionalDay key = if KM.member key o then Just <$> day key else pure Nothing
      pay = optionalDay "payable_date"
      record = optionalDay "record_date"
      dates = PaymentDates <$> record <*> pay
      due = optionalDay "due_bill_redemption_date"
      -- The REST data_quality description explicitly allows these omissions
      -- even though the full record schema lists the fields as required.
      ex = case source of
        Rest -> optionalDay "ex_date"
        Stream -> Just <$> day "ex_date"
      cusip obj key = case source of
        Rest -> obj .:! key
        Stream -> Just <$> obj .: key
      effective = day "effective_date"
      asset prefix = Security <$> o .: (prefix <> "symbol") <*> cusip o (prefix <> "cusip")
                              <*> o .:! (prefix <> "isin")
      leg = withObject "stock movement" $ \v -> do
        -- Only the SSE movement schema sets additionalProperties to false.
        let allowed = ["symbol","cusip","isin","new_rate","source_rate"]
        unless (source == Rest || all (`elem` allowed) (KM.keys v)) $
          fail "unknown field in stream stock movement"
        replacementAsset <- Security <$> v .: "symbol" <*> cusip v "cusip" <*> v .:! "isin"
        Allocation replacementAsset <$> v .: "new_rate" <*> v .: "source_rate"
      gains = do
        long <- o .:! "long_term_rate"
        short <- o .:! "short_term_rate"
        case (long, short) of
          (Just l, Just s) -> pure (Combined l s)
          (Just l, Nothing) -> pure (LongTerm l)
          (Nothing, Just s) -> pure (ShortTerm s)
          _ -> fail "expected at least one capital gains rate"
  details <- case kind of
    CapitalGainsDistributionType ->
      CapitalGainsDistribution <$> asset "" <*> ex <*> dates <*> gains
    CashDividendType ->
      CashDividend <$> asset "" <*> ex <*> dates <*> o .: "rate" <*> o .: "special"
        <*> o .: "foreign" <*> o .:! "sub_type" <*> optionalDay "due_bill_on_date"
        <*> optionalDay "due_bill_off_date"
    CashMergerType ->
      CashMerger <$> asset "acquiree_" <*> o .:! "acquirer_symbol" <*> o .:! "acquirer_cusip"
        <*> o .:! "acquirer_isin" <*> o .: "rate" <*> effective <*> pay
    ForwardSplitType ->
      ForwardSplit <$> asset "" <*> ex <*> dates <*> o .: "old_rate" <*> o .: "new_rate" <*> due
    NameChangeType -> NameChange <$> asset "old_" <*> asset "new_"
    PartialCallType ->
      PartialCall <$> o .: "symbol" <*> o .:! "cusip" <*> o .:! "isin" <*> dates
        <*> o .:! "price" <*> o .:! "dividend_rate" <*> o .:! "lottery_type"
        <*> optionalDay "lottery_date" <*> optionalDay "results_publication_date"
    RedemptionType -> Redemption <$> asset "" <*> o .: "rate" <*> pay
    ReorganizationType -> do
      movements <- o .:! "stock_movements" >>= traverse (traverse leg)
      Reorganization <$> asset "" <*> effective <*> pay <*> o .:! "cash_rate" <*> pure movements
    ReverseSplitType -> do
      old <- Security <$> o .: "symbol" <*> cusip o "old_cusip" <*> o .:! "old_isin"
      ReverseSplit old <$> o .:! "new_symbol" <*> cusip o "new_cusip" <*> o .:! "new_isin"
        <*> o .: "old_rate" <*> o .: "new_rate" <*> ex <*> dates
    RightsDistributionType ->
      RightsDistribution <$> asset "source_" <*> asset "new_" <*> o .: "rate"
        <*> ex <*> day "payable_date" <*> record <*> optionalDay "expiration_date"
    SpinOffType ->
      SpinOff <$> asset "source_" <*> asset "new_" <*> o .: "source_rate" <*> o .: "new_rate"
        <*> ex <*> dates <*> due
    StockAndCashMergerType ->
      StockAndCashMerger <$> asset "acquirer_" <*> o .: "acquirer_rate"
        <*> asset "acquiree_" <*> o .: "acquiree_rate" <*> o .: "cash_rate" <*> effective <*> pay
    StockDividendType ->
      StockDividend <$> asset "" <*> ex <*> dates <*> o .: "rate" <*> o .:! "additional_rate"
    StockMergerType ->
      StockMerger <$> asset "acquirer_" <*> o .: "acquirer_rate"
        <*> asset "acquiree_" <*> o .: "acquiree_rate" <*> effective <*> pay
    UnitSplitType ->
      UnitSplit <$> asset "old_" <*> o .: "old_rate" <*> asset "new_" <*> o .: "new_rate"
        <*> asset "alternate_" <*> o .: "alternate_rate" <*> effective <*> pay
    WorthlessRemovalType -> WorthlessRemoval <$> asset ""
  CorporateAction <$> o .: "id" <*> day "process_date" <*> o .:! "currency" <*> pure details
