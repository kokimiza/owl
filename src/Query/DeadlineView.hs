{- | 期限の一覧（設計書 6.27, FR-DLN-003）。

帳簿の状態（納税者の属性・契約台帳・完了記録）と、帳簿が採用した法令の
規則の組から、期間内の期限を根拠付きで導出し、貸付・借入の返済の回と日付順に並べる。税務系の規則は課税期間の
属性が指す規則の組（'profileRules'）から供給し、その組を採用していなければ
税務系の期限は出さず、足りない組の版を示す（黙って別の版で代用しない）。
-}
module Query.DeadlineView
    ( DeadlineView (..)
    , DueItem (..)
    , deadlineView
    , deadlineOutlook
    , dueItemOn
    , isSettled
    )
where

import Data.Containers.ListUtils (nubOrd)
import Data.Either (partitionEithers)
import Data.List (sortOn)
import Data.Maybe (isJust)
import Data.Time.Calendar
    ( Day
    , addDays
    , addGregorianYearsClip
    )

import Domain.Book.Context (deadlineRuleSets)
import Domain.Book.State
    ( BookState
    , bookContracts
    , bookDeadlines
    , bookTaxpayer
    )
import Domain.Contract (findAllContracts)
import Domain.Contract.Schedule (PlannedLine (..))
import Domain.Deadline
    ( Deadline (..)
    , completionOn
    , deriveContractDeadlines
    , deriveTaxDeadlines
    , findCompletion
    )
import Domain.LegalRule (RuleSetVersion)
import Domain.Shared.DateRange (rangeEnd, rangeStart)
import Domain.Taxpayer
    ( PeriodProfile (..)
    , TaxPeriodId
    , currentProfiles
    , findTaxpayer
    , isBusinessPeriod
    )
import Query.ScheduleView (PaymentStatus (Paid), ScheduleView (..), paymentStatus, scheduleViews)


-- | 日付の決まっている予定。
data DueItem
    = DueDeadline Deadline
    | -- | 貸付・借入の予定の一回（6.34）。済んだかどうかは、対応付けた仕訳から決まる
      DuePayment ScheduleView PlannedLine
    deriving stock (Eq, Show)


dueItemOn :: DueItem -> Day
dueItemOn = \case
    DueDeadline deadline -> deadlineDueOn deadline
    DuePayment _ line -> dueOn line


-- | 済んだことが記録で確かめられるか。
isSettled :: DueItem -> Bool
isSettled = \case
    DueDeadline deadline -> isJust (deadlineCompletedOn deadline)
    DuePayment view line -> paymentStatus view line == Paid


data DeadlineView = DeadlineView {
    viewDueItems :: [DueItem]
    , viewMissingRuleSets :: [RuleSetVersion]
    -- ^ 属性が指すが帳簿に採用されていない規則の組の版。
    , viewHasTaxpayer :: Bool
    , viewUnjudgedPeriods :: [TaxPeriodId]
    -- ^ 事業をしていないので、税務の期限を示さない課税期間（FR-TXP-006）。期限がないという意味ではない
    }
    deriving stock (Eq, Show)


{- | 期間 [from, until] の期限と返済の回を、日付の順に返す。完了記録は期限に付けて示す。

返済の条件と定額の支払条件は同じ契約に並べて持てないので（6.34.2）、一つの支払いは一度だけ現れる（PS8）。
-}
deadlineView :: Day -> Day -> Day -> BookState -> DeadlineView
deadlineView today from end state =
    DeadlineView {
        viewDueItems = sortOn dueItemOn (map DueDeadline (taxDeadlines <> contractDeadlines) <> payments)
        , viewMissingRuleSets = missing
        , viewHasTaxpayer = isJust taxpayer
        , viewUnjudgedPeriods =
            [ profilePeriod p
            | p <- foldMap currentProfiles taxpayer
            , not (isBusinessPeriod p)
            , -- 申告や納付の期限は、課税期間が終わった後の 1 年の間に来る
            rangeStart (profileRange p) <= end
            , addGregorianYearsClip 1 (rangeEnd (profileRange p)) >= from
            ]
        }
    where
        -- 記録した Tx はここでは示さないので、履歴を渡さない
        payments =
            [ DuePayment view line
            | view <- scheduleViews today Nothing [] state
            , line <- either (const []) id (viewLines view)
            , from <= dueOn line && dueOn line <= end
            ]
        taxpayer = findTaxpayer (bookTaxpayer state)
        (unadopted, supplied) = partitionEithers (deadlineRuleSets state)
        missing = nubOrd unadopted
        taxDeadlines =
            [ markCompleted deadline
            | (profile, rules) <- supplied
            , deadline <- deriveTaxDeadlines from end rules [profile]
            ]
        contractDeadlines =
            map markCompleted $
                deriveContractDeadlines from end (findAllContracts (bookContracts state))
        markCompleted deadline =
            deadline {
                deadlineCompletedOn =
                    completionOn <$> findCompletion (deadlineKey deadline) (bookDeadlines state)
                }


{- | 画面で見渡す期限：今日から 1 年先までと、過ぎた期限を見落とさないための 90 日前から。
期間を選ばない画面のための範囲で、選ぶときは 'deadlineView' に期間を渡す。
-}
deadlineOutlook :: Day -> BookState -> DeadlineView
deadlineOutlook today = deadlineView today (addDays (-90) today) (addGregorianYearsClip 1 today)
