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
-- Preserve the original UUID spelling. Equality and ordering compare
-- text case-sensitively. Hexadecimal case changes can produce unequal IDs.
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
  = CapitalGainsDistributionType -- ^ Select capital gains distribution actions.
  | CashDividendType -- ^ Select cash dividend actions.
  | CashMergerType -- ^ Select cash merger actions.
  | ForwardSplitType -- ^ Select forward split actions.
  | NameChangeType -- ^ Select name change actions.
  | PartialCallType -- ^ Select partial call actions.
  | RedemptionType -- ^ Select redemption actions.
  | ReorganizationType -- ^ Select reorganization actions.
  | ReverseSplitType -- ^ Select reverse split actions.
  | RightsDistributionType -- ^ Select rights distribution actions.
  | SpinOffType -- ^ Select spin off actions.
  | StockAndCashMergerType -- ^ Select stock and cash merger actions.
  | StockDividendType -- ^ Select stock dividend actions.
  | StockMergerType -- ^ Select stock merger actions.
  | UnitSplitType -- ^ Select unit split actions.
  | WorthlessRemovalType -- ^ Select worthless removal actions.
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
data Region
  = US -- ^ Select US actions.
  | NonUS -- ^ Select actions outside the US.
  | AllRegions -- ^ Include both regions.
  deriving (Eq, Show)

-- | Common wire spelling for the REST and SSE region selectors.
regionText :: Region -> Text
regionText US = "us"
regionText NonUS = "non_us"
regionText AllRegions = "all"

-- | Identity, processing date, optional currency and variant-specific fields.
-- Empty currency and ISIN values are preserved verbatim.
data CorporateAction amount
  = -- | Common identity and processing metadata with a typed payload.
    CorporateAction
      { actionId :: ActionId -- ^ Identifier shared by revisions of a corporate action.
      , processDate :: Day -- ^ Processing day, distinct from the ex-date.
      , actionCurrency :: Maybe Text -- ^ Separate currency field. An empty value does not establish a denomination.
      , actionDetails :: ActionDetails amount -- ^ Variant-specific terms of the action.
      }
  deriving (Eq, Show)

-- | Security in a role such as acquirer, source or replacement. REST
-- can omit the CUSIP even on processed actions. An empty value remains
-- distinct from an absent one. Stream securities require the key.
data Security
  = -- | Symbol and any available security identifiers.
    Security
      { securitySymbol :: Text -- ^ Provider symbol identifying the instrument.
      , securityCusip :: Maybe Text -- ^ CUSIP when provided.
      , securityIsin :: Maybe Text -- ^ ISIN when provided.
      }
  deriving (Eq, Show)

-- | A reorganization can deliver several replacement securities.
data Allocation a
  = -- | A replacement security and its conversion ratio.
    Allocation
      { replacement :: Security -- ^ Security delivered in the reorganization.
      , replacementRate :: a -- ^ Replacement units in the conversion ratio.
      , sourceRate :: a -- ^ Source units in the conversion ratio.
      }
  deriving (Eq, Show)

-- | Optional record and payment dates on distributions and splits.
data PaymentDates
  = -- | The record and payment dates when available.
    PaymentDates
      { recordDate :: Maybe Day -- ^ Date used to determine holders of record.
      , payableDate :: Maybe Day -- ^ Scheduled payment date.
      }
  deriving (Eq, Show)

-- | SSE capital-gains payments are per share. At least one leg is present. The combined case gives long then short.
data GainRates a
  = LongTerm a -- ^ Long-term component only.
  | ShortTerm a -- ^ Short-term component only.
  | Combined a a -- ^ Long-term rate followed by short-term rate.
  deriving (Eq, Show)

-- | Optional subtype for cash dividends.
-- An unfamiliar wire label fails decoding of the containing row.
data DividendType
  = Interest -- ^ The distribution represents interest.
  | ReturnOfCapital -- ^ The distribution returns capital.
  deriving (Eq, Show)
instance FromJSON DividendType where
  parseJSON = withText "DividendType" $ \x -> case x of
    "interest" -> pure Interest
    "return_of_capital" -> pure ReturnOfCapital
    _ -> fail "unknown dividend subtype"

-- | Drawing in which the partial call was allocated.
-- An unfamiliar wire label fails decoding of the containing row.
data LotteryType
  = Original -- ^ Initial drawing.
  | Supplemental -- ^ Additional drawing.
  deriving (Eq, Show)
instance FromJSON LotteryType where
  parseJSON = withText "LotteryType" $ \x -> case x of
    "original" -> pure Original
    "supplemental" -> pure Supplemental
    _ -> fail "unknown lottery type"

-- | Match on the constructor before accessing variant fields.
-- SSE units below follow the stream schema. The REST schema gives less
-- detail. Check the action terms and currency before using a cash rate.
-- Amounts are 'Scientific' for REST and 'Decimal' for the stream.
-- An incomplete REST action can omit its ex-date or a CUSIP. The
-- corresponding required fields are checked on stream mutations.
-- Successful REST or SSE parsing does not exclude zero ratio operands.
-- Before computing split, allocation, spin-off, merger or unit-split
-- quantities, check the denominator and validate the terms.
data ActionDetails a
  = -- | A distribution with short-term or long-term gains.
    CapitalGainsDistribution
      { security :: Security -- ^ Security affected by this action.
      , exDate :: Maybe Day -- ^ Date on which the security trades without the entitlement.
      , payments :: PaymentDates -- ^ Available record and payment dates.
      , gainRates :: GainRates a -- ^ Long-term or short-term components, or both.
      }
  | -- | Cash paid to holders of the security.
    -- SSE rate is cash per share held.
    CashDividend
      { security :: Security -- ^ Security affected by this action.
      , exDate :: Maybe Day -- ^ Date on which the security trades without the entitlement.
      , payments :: PaymentDates -- ^ Available record and payment dates.
      , rate :: a -- ^ Action-specific rate. See the constructor for its basis.
      , special :: Bool -- ^ Whether the dividend is classified as special.
      , foreignIssuer :: Bool -- ^ Whether the issuer is foreign.
      , dividendType :: Maybe DividendType -- ^ Optional classification of the distribution.
      , dueBillOn :: Maybe Day -- ^ First due bill date.
      , dueBillOff :: Maybe Day -- ^ End of the due bill period.
      }
  | -- | Cash consideration for the acquired security.
    -- SSE rate is cash per acquired share.
    CashMerger
      { acquiree :: Security -- ^ Security being acquired.
      , buyerSymbol :: Maybe Text -- ^ Buyer symbol, when known.
      , buyerCusip :: Maybe Text -- ^ CUSIP of the identified security when available.
      , buyerIsin :: Maybe Text -- ^ ISIN of the identified security when available.
      , rate :: a -- ^ Action-specific rate. See the constructor for its basis.
      , effectiveDate :: Day -- ^ Day on which the change takes effect.
      , payable :: Maybe Day -- ^ Date consideration is payable, if known.
      }
  | -- | Share conversion in a forward split.
    ForwardSplit
      { security :: Security -- ^ Security affected by this action.
      , exDate :: Maybe Day -- ^ Date on which the security trades without the entitlement.
      , payments :: PaymentDates -- ^ Available record and payment dates.
      , oldRate :: a -- ^ Original units in the conversion ratio.
      , newRate :: a -- ^ Resulting units in the conversion ratio.
      , dueBillRedemption :: Maybe Day -- ^ Due bill redemption date.
      }
  | -- | Security identifiers before and after a name change.
    NameChange
      { oldSecurity :: Security -- ^ Security before the change.
      , newSecurity :: Security -- ^ Resulting security or issued leg. See the constructor for its role.
      }
  | -- | A partial redemption with optional lottery information.
    PartialCall
      { callSymbol :: Text -- ^ Symbol subject to the partial call.
      , callCusip :: Maybe Text -- ^ CUSIP of the identified security when available.
      , callIsin :: Maybe Text -- ^ ISIN of the identified security when available.
      , payments :: PaymentDates -- ^ Available record and payment dates.
      , callPrice :: Maybe a -- ^ SSE price paid per called share.
      , dividendRate :: Maybe a -- ^ Dividend rate associated with the called shares.
      , lotteryType :: Maybe LotteryType -- ^ Drawing used for allocation.
      , lotteryDate :: Maybe Day -- ^ Date of the allocation drawing.
      , resultsPublicationDate :: Maybe Day -- ^ Publication date for the drawing results.
      }
  | -- | A security redeemed at the supplied rate.
    -- SSE rate is cash per redeemed share.
    Redemption
      { security :: Security -- ^ Security affected by this action.
      , rate :: a -- ^ Action-specific rate. See the constructor for its basis.
      , payable :: Maybe Day -- ^ Date consideration is payable, if known.
      }
  | -- | Reorganization with possible cash or replacement securities.
    Reorganization
      { security :: Security -- ^ Security affected by this action.
      , effectiveDate :: Day -- ^ Day on which the change takes effect.
      , payable :: Maybe Day -- ^ Date consideration is payable, if known.
      , reorganizationCash :: Maybe a -- ^ SSE cash paid per source share.
      , stockMovements :: Maybe [Allocation a] -- ^ Securities and ratios in the reorganization.
      }
  | -- | Share conversion in a reverse split.
    ReverseSplit
      { oldSecurity :: Security -- ^ Security before the change.
      , newSymbol :: Maybe Text -- ^ Symbol after the change when available.
      , newCusip :: Maybe Text -- ^ CUSIP of the identified security when available.
      , newIsin :: Maybe Text -- ^ ISIN of the identified security when available.
      , oldRate :: a -- ^ Original units in the conversion ratio.
      , newRate :: a -- ^ Resulting units in the conversion ratio.
      , exDate :: Maybe Day -- ^ Date on which the security trades without the entitlement.
      , payments :: PaymentDates -- ^ Available record and payment dates.
      }
  | -- | Rights issued to holders of the source security.
    -- SSE rate is rights per source share.
    -- The new security identifies the right issued.
    RightsDistribution
      { sourceSecurity :: Security -- ^ Security giving rise to the distribution.
      , newSecurity :: Security -- ^ Resulting security or issued leg. See the constructor for its role.
      , rate :: a -- ^ Action-specific rate. See the constructor for its basis.
      , exDate :: Maybe Day -- ^ Date on which the security trades without the entitlement.
      , rightsPayable :: Day -- ^ Payment date for the rights.
      , rightsRecord :: Maybe Day -- ^ Record date for the rights.
      , expiration :: Maybe Day -- ^ Last date of the rights.
      }
  | -- | Distribution of a new security from an existing holding.
    -- The new security is the spin-off. SSE delivers newRate shares of
    -- the new company for each spinSourceRate parent shares.
    SpinOff
      { sourceSecurity :: Security -- ^ Security giving rise to the distribution.
      , newSecurity :: Security -- ^ Resulting security or issued leg. See the constructor for its role.
      , spinSourceRate :: a -- ^ Source units used to calculate the spin-off allocation.
      , newRate :: a -- ^ Resulting units in the conversion ratio.
      , exDate :: Maybe Day -- ^ Date on which the security trades without the entitlement.
      , payments :: PaymentDates -- ^ Available record and payment dates.
      , dueBillRedemption :: Maybe Day -- ^ Due bill redemption date.
      }
  | -- | A merger involving shares and cash.
    StockAndCashMerger
      { acquirer :: Security -- ^ Acquiring security in the merger.
      , acquirerRate :: a -- ^ Acquirer units in the merger ratio.
      , acquiree :: Security -- ^ Security being acquired.
      , acquireeRate :: a -- ^ Acquiree units in the merger ratio.
      , cashRate :: a -- ^ SSE extra cash per acquired share.
      , effectiveDate :: Day -- ^ Day on which the change takes effect.
      , payable :: Maybe Day -- ^ Date consideration is payable, if known.
      }
  | -- | Distribution paid in securities.
    -- The post-dividend share ratio for a five percent dividend is @1.05@.
    -- The SSE schema defines the extra shares as @rate - 1@ (@0.05@).
    -- The decoder parses the two fields independently without checking that equation.
    StockDividend
      { security :: Security -- ^ Security affected by this action.
      , exDate :: Maybe Day -- ^ Date on which the security trades without the entitlement.
      , payments :: PaymentDates -- ^ Available record and payment dates.
      , rate :: a -- ^ Action-specific rate. See the constructor for its basis.
      , additionalRate :: Maybe a -- ^ Additional shares per share held, when supplied.
      }
  | -- | Exchange of shares in a merger.
    StockMerger
      { acquirer :: Security -- ^ Acquiring security in the merger.
      , acquirerRate :: a -- ^ Acquirer units in the merger ratio.
      , acquiree :: Security -- ^ Security being acquired.
      , acquireeRate :: a -- ^ Acquiree units in the merger ratio.
      , effectiveDate :: Day -- ^ Day on which the change takes effect.
      , payable :: Maybe Day -- ^ Date consideration is payable, if known.
      }
  | -- | Separation of a unit into component securities.
    -- The new security is the primary leg. For SSE, newRate and
    -- alternateRate are primary and secondary shares delivered per unit.
    UnitSplit
      { oldSecurity :: Security -- ^ Security before the change.
      , oldRate :: a -- ^ Original units in the conversion ratio.
      , newSecurity :: Security -- ^ Resulting security or issued leg. See the constructor for its role.
      , newRate :: a -- ^ Resulting units in the conversion ratio.
      , alternateSecurity :: Security -- ^ Other security distributed in the unit split.
      , alternateRate :: a -- ^ Secondary shares delivered per unit on SSE.
      , effectiveDate :: Day -- ^ Day on which the change takes effect.
      , payable :: Maybe Day -- ^ Date consideration is payable, if known.
      }
  | -- | Removal of a worthless security.
    WorthlessRemoval
      { security :: Security -- ^ Security affected by this action.
      }
  deriving (Eq, Show)

data Source = Rest | Stream deriving Eq

-- | Decode one member of a REST group. REST permits missing CUSIPs
-- and ex-dates even for processed actions.
-- Optional dates and identifiers may be absent but explicit null fails.
-- Both decoders require at least one capital-gains rate. Unknown keys
-- in a reorganization stock movement fail on SSE and are allowed on REST.
parseRestAction :: ActionType -> Value -> Parser (CorporateAction Scientific)
parseRestAction = parseAction Rest

-- | Decode the @ca@ object belonging to a known SSE discriminator.
-- Required stream fields must be present even on deletions.
-- Optional dates and identifiers may be absent but explicit null fails.
-- Both decoders require at least one capital-gains rate. Unknown keys
-- in a reorganization stock movement fail on SSE and are allowed on REST.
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
