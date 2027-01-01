{-# LANGUAGE OverloadedStrings #-}

-- | Corporate actions on the REST origin from 'Alpaca.MarketData.Common.restBaseUrl'. This is a
-- query by processing date or ID. For mutations see "Alpaca.Streaming.CorporateActions".
module Alpaca.MarketData.CorporateActions
  ( corporateActions, ActionQuery (..), defaultActionQuery, nextActionPage
  , Selection (..), ActionFilters (..), defaultActionFilters, Region (..), DataQuality (..)
  , ActionId, actionIdText, parseActionId, ActionType (..), actionName
  , ActionPage (..), CorporateAction (..), ActionDetails (..)
  , Security (..), Allocation (..), PaymentDates (..), GainRates (..)
  , DividendType (..), LotteryType (..)
  ) where

import Data.Aeson (FromJSON (..), Object, withObject, (.:))
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KM
import Data.List.NonEmpty (NonEmpty, toList)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Scientific (Scientific)
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time (Day)
import Alpaca.Endpoint (Endpoint)
import Alpaca.MarketData.Common (Sort)
import Alpaca.MarketData.CorporateActions.Types
import Alpaca.MarketData.Internal
import Alpaca.MarketData.Time (dayText)
import Alpaca.Models (PageToken (..))

-- | Filtering by completeness is separate from processing status.
-- Processed actions can lack fields. An unprocessed action with all
-- required fields can also pass the default filter.
data DataQuality
  = Complete -- ^ Exclude only unprocessed actions still missing required fields.
  | AllData -- ^ Include matching records regardless of field completeness.
  deriving (Eq, Show)

-- | Filters on the inclusive processing date range. Both bounds default
-- to today, region to 'US' and quality to 'Complete'. Empty lists omit a filter.
data ActionFilters
  = -- | Restrict actions by security and processing attributes.
    ActionFilters
      { actionSymbols :: [Text] -- ^ Restrict the search to these security symbols.
      , actionCusips :: [Text] -- ^ Restrict the search to these CUSIP identifiers.
      , actionTypes :: [ActionType] -- ^ Action categories to include. Empty omits the filter.
      , actionRegion :: Maybe Region -- ^ Geographic filter. Omission selects US actions.
      , actionStart :: Maybe Day -- ^ First included processing day. Defaults to today.
      , actionEnd :: Maybe Day -- ^ Last included processing day. Defaults to today.
      , actionQuality :: Maybe DataQuality -- ^ Completeness filter. Even 'Complete' can include unprocessed records.
      }
  deriving (Eq, Show)

-- | Omit all filter parameters.
defaultActionFilters :: ActionFilters
defaultActionFilters = ActionFilters [] [] [] Nothing Nothing Nothing Nothing

-- | An ID lookup excludes every filter, including CUSIPs and quality.
data Selection
  = ByIds (NonEmpty ActionId) -- ^ Select actions by a nonempty collection of identifiers.
  | ByFilters ActionFilters -- ^ Select actions by security, processing date and other filters.
  deriving (Eq, Show)

-- | Limit (1–1,000, default 100), page token and order apply to the entire selection.
-- The documented sort default is ascending.
data ActionQuery
  = -- | Combine a selection with ordering and pagination.
    ActionQuery
      { actionSelection :: Selection -- ^ Select specific identifiers or a set of filters.
      , actionLimit :: Maybe Int -- ^ Maximum results requested per page, subject to the route limit.
      , actionPageToken :: Maybe PageToken -- ^ Opaque cursor from the preceding response.
      , actionSort :: Maybe Sort -- ^ Requested result ordering. Omission leaves the default to the service.
      }
  deriving (Eq, Show)

-- | Use server defaults. Set explicit dates before paging across midnight.
defaultActionQuery :: ActionQuery
defaultActionQuery = ActionQuery (ByFilters defaultActionFilters) Nothing Nothing Nothing

-- | Describe @GET /v1/corporate-actions@ with unescaped query values.
-- Reject a limit outside 1–1,000 or an empty cursor. For filters, also
-- reject reversed dates, years outside 0000–9999 and empty symbols or
-- CUSIPs or those containing commas, whitespace or control characters.
corporateActions :: ActionQuery -> Either Text (Endpoint () ActionPage)
corporateActions q = do
  selection <- case actionSelection q of
    ByIds ids -> pure (csv "ids" actionIdText (toList ids))
    ByFilters f -> do
      syms <- symbolFilter "symbols" (actionSymbols f)
      cusips <- symbolFilter "cusips" (actionCusips f)
      start <- traverse dayText (actionStart f)
      end <- traverse dayText (actionEnd f)
      case (actionStart f, actionEnd f) of
        (Just a, Just b) | a > b -> Left "start must not be after end"
        _ -> pure ()
      let quality Complete = "complete"
          quality AllData = "all"
      pure $ syms ++ cusips ++ csv "types" actionName (actionTypes f)
        ++ optional "region" (regionText <$> actionRegion f)
        ++ optional "start" start ++ optional "end" end
        ++ optional "data_quality" (quality <$> actionQuality f)
  page <- pagination 1000 (actionLimit q) (actionPageToken q)
  pure $ get ["v1","corporate-actions"] $
    selection ++ page ++ optional "sort" (sortValue <$> actionSort q)

-- | Only groups present on the wire appear in the map. Unknown groups
-- are retained separately. Known groups always require typed rows.
-- The @next_page_token@ key is required. Null ends pagination. A nonempty
-- string continues. An empty string fails decoding.
data ActionPage
  = -- | Separate recognized action groups from unfamiliar groups.
    ActionPage
      { actionGroups :: Map ActionType [CorporateAction Scientific] -- ^ Recognized actions grouped by type.
      , otherActionGroups :: Object -- ^ Unrecognized action groups retained for inspection.
      , actionNextToken :: Maybe PageToken -- ^ Continuation cursor, absent when the result is complete.
      }
  deriving (Eq, Show)

-- | Decode recognized action groups by type. Preserve other groups separately.
instance FromJSON ActionPage where
  parseJSON = withObject "ActionPage" $ \o -> do
    groups <- o .: "corporate_actions"
    let keys = [(kind,Key.fromText (actionName kind <> "s")) | kind <- [minBound..maxBound]]
        known = Map.fromList [(kind,rows) | (kind,key) <- keys, Just rows <- [KM.lookup key groups]]
        other = foldr (KM.delete . snd) groups keys
        rowsFor kind value = parseJSON value >>= traverse (parseRestAction kind)
    ActionPage <$> Map.traverseWithKey rowsFor known <*> pure other <*> cursor o

-- | Resume even when all action groups are empty. The caller budgets
-- requests and checks for repeated tokens.
-- An absent cursor and an empty token both return 'Nothing'. Strict page
-- decoding rejects empty strings. Check separately restored cursors first.
nextActionPage :: ActionPage -> ActionQuery -> Maybe ActionQuery
nextActionPage page q = do
  token <- actionNextToken page
  if Text.null (unPageToken token) then Nothing else Just q { actionPageToken = Just token }
