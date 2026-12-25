{- | プレゼンター：返済の予定（@owl schedule@、設計書 6.34.5・6.34.7）。

金額だけでなく、利息の計算の根拠・条件を決めた記録・対応付けた仕訳を示す。残りは契約上の額であり、
支払いを仕訳で確かめられるのは対応付けた回だけであることを必ず添える。
-}
module Interface.Presenter.Contract.Schedule
    ( presentScheduleList
    , presentComingPayments
    , presentWholeSchedule
    , presentPayments
    , presentComparison
    , warningTexts
    , nextText
    , endingText
    , balanceText
    , scheduleTitle
    , paymentLines
    , lineName
    , paymentStatusText
    , pastText
    , amendmentText
    , amendmentLine
    , marked
    , moneyText
    , roundingText
    , presentCandidates
    , scheduleDocument
    , scheduleNotes
    )
where

import Interface.Catalog.Journal.JournalList (moneyText)
import Interface.Presenter.Contract.Schedule.Answer
import Interface.Presenter.Contract.Schedule.Document
import Interface.Presenter.Contract.Schedule.Listing
import Interface.Presenter.Contract.Schedule.Payment
import Interface.Presenter.Contract.Schedule.Show
import Interface.Presenter.Contract.Schedule.Words

