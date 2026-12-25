-- | 規則の値と出典の表（設計書 6.19）。
module Infrastructure.RuleData.Value
    ( ValueTable (..)
    , PurposeName (..)
    , deadlineTable
    , StartTable (..)
    , SourceTable (..)
    )
where

import Data.Text (Text)
import Toml.Schema (FromValue (..), ParseTable, optKey, parseTableFromValue, reqKey, reqKeyOf)

import Data.Text qualified as T

import Domain.Contract.Purpose (SettlementPurpose (..))
import Domain.Deadline.Types (DeadlineCategory (..))
import Domain.LegalRule
    ( DeadlineValue (..)
    , PeriodBasis (..)
    , RuleValue (..)
    , Source (..)
    , StartRule (..)
    )
import Domain.Shared.Money (functionalMoney)
import Infrastructure.RuleData.Matcher

import Domain.Deadline.Types qualified as Due


newtype ValueTable = ValueTable {unValue :: RuleValue}


instance FromValue ValueTable where
    fromValue =
        parseTableFromValue $
            fmap ValueTable $
                reqKey "kind" >>= \case
                    "retention" -> RetentionPeriod <$> (unStart <$> reqKey "start") <*> reqKey "years"
                    "percentage" -> Percentage <$> reqKeyOf "rate" decimal
                    "threshold" -> Threshold . functionalMoney <$> reqKey "yen"
                    "amount-cap" -> AmountCap . functionalMoney <$> reqKey "yen"
                    "minimum-count" -> MinimumCount <$> reqKey "count"
                    "flag" -> Flag <$> reqKey "flag"
                    "allocation-order" ->
                        AllocationOrder
                            <$> reqKeyOf
                                "order"
                                (fmap (fmap unPurpose) . fromValue)
                    "deadline" -> DeadlinePeriod <$> deadlineTable
                    other -> fail ("unknown value kind " <> T.unpack (other :: Text))


newtype PurposeName = PurposeName {unPurpose :: SettlementPurpose}


instance FromValue PurposeName where
    fromValue =
        fmap PurposeName
            . enum "purpose" [("fees", Fees), ("interest", Interest), ("principal", Principal)]


-- | 期限の規則の値（設計書 6.27）。区分は税務系だけを受け付ける。
deadlineTable :: ParseTable l DeadlineValue
deadlineTable =
    DeadlineValue
        <$> reqKeyOf
            "category"
            ( enum
                "deadline category"
                [("tax-filing", TaxFiling), ("tax-payment", TaxPayment), ("notification", Notification)]
            )
        <*> offsetTable
        <*> (maybe False id <$> optKey "filing-extension")
        <*> (maybe True id <$> optKey "defer-on-holiday")
    where
        offsetTable =
            reqKey "offset" >>= \case
                "months-after-period-end" -> Due.MonthsAfterPeriodEnd <$> reqKey "months"
                "fixed-day-after-period-end" ->
                    Due.FixedDayAfterPeriodEnd <$> reqKey "months" <*> reqKey "day"
                "days-after-period-end" -> Due.DaysAfterPeriodEnd <$> reqKey "days"
                "months-after-period-start" -> Due.MonthsAfterPeriodStart <$> reqKey "months"
                other -> fail ("unknown deadline offset " <> T.unpack (other :: Text))


newtype StartTable = StartTable {unStart :: StartRule}


instance FromValue StartTable where
    fromValue =
        parseTableFromValue $
            fmap StartTable $
                reqKey "kind" >>= \case
                    "day-after-in-next-year" -> DayAfterInNextYear <$> reqKey "month" <*> reqKey "day"
                    "months-after-period-end" ->
                        MonthsAfterPeriodEnd
                            <$> reqKeyOf
                                "basis"
                                ( enum
                                    "period basis"
                                    [("business-year", BusinessYear), ("consumption-tax-period", ConsumptionTaxPeriod)]
                                )
                            <*> reqKey "months"
                            <*> reqKey "filing-extension"
                    other -> fail ("unknown start kind " <> T.unpack (other :: Text))


newtype SourceTable = SourceTable {unSource :: Source}


instance FromValue SourceTable where
    fromValue =
        parseTableFromValue
            $ fmap SourceTable
            $ Source
                <$> reqKey "authority"
                <*> reqKey "title"
                <*> reqKey "url"
                <*> reqKey "published-on"
                <*> reqKey "provision"
                <*> optKey "verified-on"
