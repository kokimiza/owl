-- | 申告・納付の期限の規則（版と出典を持つ）。
module Domain.Deadline.Rule
    ( DeadlineRule (..)
    , validateRule
    , monthEndOf
    , dueOn
    , ruleAppliesTo
    , deadlineRuleFromLegalRule
    )
where

import Data.Data (Data)
import Data.Text (Text)
import Data.Time.Calendar
    ( Day
    , addDays
    , addGregorianMonthsClip
    , fromGregorian
    , gregorianMonthLength
    , toGregorian
    )
import GHC.Generics (Generic)

import Data.Text qualified as T

import Domain.Deadline.Types
import Domain.LegalRule
    ( Applicability (..)
    , Condition (..)
    , ConsumptionTaxStatus
    , DeadlineValue (..)
    , LegalRule (..)
    , ReviewStatus
    , RuleValue (..)
    , Source (..)
    , TaxpayerType
    , ruleIdText
    )
import Domain.Shared.DateRange (rangeEnd, rangeStart)
import Domain.Taxpayer.Profile (PeriodProfile (..))

import Domain.LegalRule qualified as LegalRule


-- | 期限の規則。法令・制度に基づく値はここにデータとして入る。
data DeadlineRule = DeadlineRule {
    -- 規則の識別子（例：@income-tax.filing@）。根拠の表示に使う。
    ruleKey :: Text
    , ruleTitle :: Text
    , ruleCategory :: DeadlineCategory
    , ruleTaxpayers :: [TaxpayerType]
    -- ^ 対象の納税者の種類。空なら限定しない。
    , ruleConsumptionTax :: Maybe ConsumptionTaxStatus
    -- ^ 消費税の課税状態による限定。'Nothing' なら限定しない。
    , ruleOffset :: DueOffset
    , ruleUseFilingExtension :: Bool
    -- ^ 申告期限の延長（'profileFilingExtension'）を加えるか。
    , ruleDeferOnHoliday :: Bool
    -- ^ 休日に当たるとき翌日に繰り延べるか（国税通則法第10条第2項等）。
    , ruleNote :: Maybe Text
    -- ^ 適用の条件（例：中間申告の要否）。期限と一緒に示す。
    , ruleBasis :: Maybe Text
    -- ^ 根拠の条項（例：所得税法第120条第1項）。
    , ruleVersionNumber :: Maybe Int
    -- ^ 規則の版。根拠の表示に使う。
    , ruleReview :: Maybe ReviewStatus
    -- ^ 規則の確認状態。下書きの規則による期限は要確認として示す。
    }
    deriving stock (Data, Eq, Generic, Show)


-- | 規則データの自己検証。空の識別子・題名と使えないずらしを拒否する。
validateRule :: DeadlineRule -> [Text]
validateRule rule =
    ["規則の識別子が空" | T.null (T.strip (ruleKey rule))]
        <> ["規則の題名が空" | T.null (T.strip (ruleTitle rule))]
        <> ["期限のずらしが使えない" | not (validDueOffset (ruleOffset rule))]
        <> ["規則の注記が空" | maybe False (T.null . T.strip) (ruleNote rule)]


monthEndOf :: Day -> Day
monthEndOf day = fromGregorian y m (gregorianMonthLength y m)
    where
        (y, m, _) = toGregorian day


dueOn :: DeadlineRule -> PeriodProfile -> Day
dueOn rule profile = case ruleOffset rule of
    MonthsAfterPeriodEnd n -> monthEndOf (addGregorianMonthsClip (toInteger (n + extension)) (rangeEnd range))
    FixedDayAfterPeriodEnd n dom ->
        let
            shifted = addGregorianMonthsClip (toInteger (n + extension)) (rangeEnd range)
            (y, m, _) = toGregorian shifted
        in
            fromGregorian y m (min dom (gregorianMonthLength y m))
    DaysAfterPeriodEnd n -> addDays (toInteger n) (rangeEnd range)
    MonthsAfterPeriodStart n -> monthEndOf (addGregorianMonthsClip (toInteger n) (rangeStart range))
    where
        range = profileRange profile
        extension = if ruleUseFilingExtension rule then profileFilingExtension profile else 0


ruleAppliesTo :: DeadlineRule -> PeriodProfile -> Bool
ruleAppliesTo rule profile =
    (null (ruleTaxpayers rule) || profileTaxpayerType profile `elem` ruleTaxpayers rule)
        && maybe True (== profileConsumptionTax profile) (ruleConsumptionTax rule)


{- | 法令の規則データから期限の規則を供給する。期限の値を持たない規則は 'Nothing'。
適用期間の判定は、課税期間の末日が適用期間に入るかで行うため、ここではしない
（呼び出し側が課税期間ごとに絞る。'Domain.Book.Context.deadlineRuleSets'）。
-}
deadlineRuleFromLegalRule :: LegalRule -> Maybe DeadlineRule
deadlineRuleFromLegalRule rule = case value rule of
    DeadlinePeriod v ->
        Just
            DeadlineRule {
                ruleKey = ruleIdText (ruleId rule)
                , ruleTitle = maybe (ruleIdText (ruleId rule)) id (ruleName rule)
                , ruleCategory = deadlineValueCategory v
                , ruleTaxpayers = forTaxpayers (appliesTo rule)
                , ruleConsumptionTax = forConsumptionTax (appliesTo rule)
                , ruleOffset = deadlineValueOffset v
                , ruleUseFilingExtension = deadlineValueUseExtension v
                , ruleDeferOnHoliday = deadlineValueDeferOnHoliday v
                , ruleNote = noteOf (preconditions rule)
                , ruleBasis = Just (provision (source rule))
                , ruleVersionNumber = Just (LegalRule.ruleVersionNumber (ruleVersion rule))
                , ruleReview = Just (review rule)
                }
    _ -> Nothing
    where
        noteOf [] = Nothing
        noteOf conditions = Just (T.intercalate "、" [text | Condition text <- conditions])
