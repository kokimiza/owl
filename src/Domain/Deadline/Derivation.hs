-- | 課税期間と契約から期限を導く。
module Domain.Deadline.Derivation
    ( DeadlineSource (..)
    , DeadlineKey (..)
    , Deadline (..)
    , deriveTaxDeadlines
    , taxDeadlines
    , deriveContractDeadlines
    , deriveDeadlines
    )
where

import Data.Data (Data)
import Data.List (sortOn)
import Data.Text (Text)
import Data.Time.Calendar (Day)
import GHC.Generics (Generic)

import Domain.Contract
    ( Contract
    , ContractId
    , contractContent
    , contractId
    , contractPayment
    , contractTitle
    , isActiveOn
    , noticeDeadline
    , paymentAmount
    , paymentDaysBetween
    , terminatedOn
    )
import Domain.Deadline.Holiday
import Domain.Deadline.Rule
import Domain.Deadline.Types
import Domain.LegalRule (ReviewStatus)
import Domain.Shared.Money (Money)
import Domain.Taxpayer.Profile
    ( PeriodProfile (..)
    , TaxPeriodId
    )


-- | 期限の根拠。なぜその期限が自分に当てはまるかを示す。
data DeadlineSource
    = FromTaxRule Text TaxPeriodId
    | FromContract ContractId
    deriving stock (Data, Eq, Generic, Show)


{- | 期限の同一性。完了記録の鍵にする。

税務系は規則と課税期間で決まり、繰り延べで日が動いても変わらない。
契約系は契約・区分・元の期限日で決まる（支払予定の回を区別する）。
-}
data DeadlineKey
    = TaxDeadlineKey Text TaxPeriodId
    | ContractDeadlineKey ContractId DeadlineCategory Day
    deriving stock (Data, Eq, Generic, Ord, Show)


data Deadline = Deadline {
    deadlineKey :: DeadlineKey
    , deadlineDueOn :: Day
    -- ^ 実際の期限日（繰り延べ後）。
    , deadlineOriginalDueOn :: Day
    -- ^ 繰り延べ前の期限日。繰り延べがなければ 'deadlineDueOn' と同じ。
    , deadlineTitle :: Text
    , deadlineCategory :: DeadlineCategory
    , deadlineSource :: DeadlineSource
    , deadlineAmount :: Maybe Money
    -- ^ 契約の支払予定など、金額が分かる場合。
    , deadlineNote :: Maybe Text
    -- ^ 適用の条件など、期限と一緒に示す注記。
    , deadlineBasis :: Maybe Text
    -- ^ 根拠の条項。
    , deadlineRuleVersion :: Maybe Int
    , deadlineRuleReview :: Maybe ReviewStatus
    , deadlineDeferralUncertain :: Bool
    -- ^ 祝日データの範囲外で、繰り延べの要否を確定できない。
    , deadlineCompletedOn :: Maybe Day
    -- ^ 完了記録がある場合の完了日。導出では 'Nothing' で、読み取り側が付ける。
    }
    deriving stock (Data, Eq, Generic, Show)


{- | 課税期間ごとの属性と規則から税務系の期限を導出する。
期間 [from, end] に入る期限だけを、期限日の順に返す。
期間の判定は繰り延べ後の実際の期限日で行う。
-}
deriveTaxDeadlines :: Day -> Day -> [DeadlineRule] -> [PeriodProfile] -> [Deadline]
deriveTaxDeadlines from end rules profiles =
    filter (\d -> from <= deadlineDueOn d && deadlineDueOn d <= end) (taxDeadlines rules profiles)


-- | 課税期間ごとの属性と規則から導出できる、すべての税務系の期限（期限日の順）。規則と属性の組ごとに一つ。
taxDeadlines :: [DeadlineRule] -> [PeriodProfile] -> [Deadline]
taxDeadlines rules profiles =
    sortOn
        deadlineDueOn
        [ Deadline {
            deadlineKey = TaxDeadlineKey (ruleKey rule) (profilePeriod profile)
            , deadlineDueOn = due
            , deadlineOriginalDueOn = original
            , deadlineTitle = ruleTitle rule
            , deadlineCategory = ruleCategory rule
            , deadlineSource = FromTaxRule (ruleKey rule) (profilePeriod profile)
            , deadlineAmount = Nothing
            , deadlineNote = ruleNote rule
            , deadlineBasis = ruleBasis rule
            , deadlineRuleVersion = ruleVersionNumber rule
            , deadlineRuleReview = ruleReview rule
            , deadlineDeferralUncertain = uncertain
            , deadlineCompletedOn = Nothing
            }
        | rule <- rules
        , null (validateRule rule)
        , profile <- profiles
        , ruleAppliesTo rule profile
        , let
            original = dueOn rule profile
            (due, uncertain) =
                if ruleDeferOnHoliday rule then deferDeadline original else (original, False)
        ]


{- | 契約台帳から、解約・更新の申出期限と支払予定日を導出する。
解約済みの契約からは導出しない。繰り延べはしない（契約の定めによる）。
-}
deriveContractDeadlines :: Day -> Day -> [Contract] -> [Deadline]
deriveContractDeadlines from end contracts =
    sortOn deadlineDueOn (noticeDeadlines <> paymentDeadlines)
    where
        live = filter (maybe True (from <) . terminatedOn) contracts
        base c due category amount =
            Deadline {
                deadlineKey = ContractDeadlineKey (contractId c) category due
                , deadlineDueOn = due
                , deadlineOriginalDueOn = due
                , deadlineTitle = contractTitle (contractContent c)
                , deadlineCategory = category
                , deadlineSource = FromContract (contractId c)
                , deadlineAmount = amount
                , deadlineNote = Nothing
                , deadlineBasis = Nothing
                , deadlineRuleVersion = Nothing
                , deadlineRuleReview = Nothing
                , deadlineDeferralUncertain = False
                , deadlineCompletedOn = Nothing
                }
        noticeDeadlines =
            [ base c due ContractNotice Nothing
            | c <- live
            , Just due <- [noticeDeadline c]
            , from <= due && due <= end
            , isActiveOn due c
            ]
        paymentDeadlines =
            [ base c due ContractPayment (fmap paymentAmount (contractPayment (contractContent c)))
            | c <- live
            , due <- paymentDaysBetween from end c
            ]


-- | 税務系と契約系を合わせて期限日の順に返す。
deriveDeadlines :: Day -> Day -> [DeadlineRule] -> [PeriodProfile] -> [Contract] -> [Deadline]
deriveDeadlines from end rules profiles contracts =
    sortOn
        deadlineDueOn
        (deriveTaxDeadlines from end rules profiles <> deriveContractDeadlines from end contracts)
