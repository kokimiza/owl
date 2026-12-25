{- | 返済の予定（設計書 6.34.5, FR-SCH-002・005・009）。

契約に記録した条件と変更から予定表を導き、条件を決めた Tx を添える。
予定と実績は混ぜない。回ごとの状態は、対応付けた仕訳の今の姿から毎回導く。対応付けのない過ぎた回は、
支払われたかどうかを言わない（払われていないとも、払われたとも決めない）。
-}
module Query.ScheduleView
    ( ScheduleView (..)
    , AmendmentView (..)
    , MatchedEntry (..)
    , MatchStanding (..)
    , PaymentStatus (..)
    , PastPayments (..)
    , matchesOf
    , paymentStatus
    , stillOwed
    , paidFor
    , paidBeyondPlan
    , pastPayments
    , scheduleViews
    , matchingSchedules
    , namesContract
    , nextLine
    , plannedBalance
    , principalDue
    , totalPrincipalDue
    , paymentOf
    , comingLines
    , amendmentsByLine
    , ScheduleWarning (..)
    , scheduleWarnings
    , differingLines
    , PaymentExplanation (..)
    , InterestDifference (..)
    , explainPayment
    , PaymentChoice
    )
where

import Domain.Contract.Progress
import Domain.Contract.Schedule
import Query.ScheduleView.Explanation
import Query.ScheduleView.Payment
import Query.ScheduleView.Projection
import Query.ScheduleView.View

