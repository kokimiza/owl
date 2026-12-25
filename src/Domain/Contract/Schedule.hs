{- | 契約条件から返済の予定表を導く（設計書 6.34, FR-SCH-001・002・005）。

予定表は保存せず、条件とその変更から毎回計算する。今日の日付も入出金も受け取らない。
契約書から読み取れない約束は既定値で補わず、型で区別して選ばせる。
予定の額は契約上の額で、会計基準による測定額ではない。
-}
module Domain.Contract.Schedule
    ( FinancingSide (..)
    , FinancingTerms (..)
    , OpeningPrincipal (..)
    , openingOn
    , openingAmount
    , RateHistory
    , RepaymentMethod (..)
    , DueDateRule (..)
    , DueDay (..)
    , HolidayRule (..)
    , InterestConvention (..)
    , DayCount (..)
    , DailyBasis (..)
    , BoundaryDays (..)
    , MovedDates (..)
    , InterestTiming (..)
    , PrepaymentInterest (..)
    , Amendment (..)
    , effectiveOn
    , TermsChange (..)
    , Prepayment (..)
    , PrepaymentEffect (..)
    , BusinessCalendar
    , LineKey (..)
    , isInstallment
    , PlannedLine (..)
    , paymentOf
    , differsFromComputed
    , ComputedFigure (..)
    , LineCalculation (..)
    , InterestSegment (..)
    , yearFraction
    , ScheduleError (..)
    , deriveSchedule
    , ScheduleItem (..)
    , InterestPosition (..)
    , PositionKind (..)
    , interestPosition
    , deriveBalanceOn
    , derivePrincipalDue
    , findLargerFinalPayment
    , findEarlierEnd
    )
where

import Domain.Contract.Schedule.Line
import Domain.Contract.Schedule.Outlook
import Domain.Contract.Schedule.Plan
import Domain.Contract.Schedule.Position
import Domain.Contract.Schedule.Terms


-- | 予定表を導く。元本の合計は当初の元本に等しく、最終回の残りは 0（PS1）。
deriveSchedule
    :: BusinessCalendar -> FinancingTerms -> [Amendment] -> Either [ScheduleError] [PlannedLine]
deriveSchedule calendar terms amendments = do
    (opened, start) <- openingProgress calendar terms amendments
    either (Left . pure) (Right . (opened <>)) (planFrom calendar terms start)
