{- | 届いた締めの検証（eyrie の設計書 8.4「締め」）。

締めの本文には、締めた人が見た検査の結果が入っている。それを使って締めの判断をやり直し、さらに今の状態で検査し直して、
締めた人が見ていない該当事項がないことを確かめる。
-}
module Domain.Book.Step.ClosingReview
    ( redecideClosing
    , isSameEvent
    , findUnseen
    )
where

import Data.List (find)
import Data.Maybe (listToMaybe)
import Data.Time.Calendar (Day)
import Data.Time.Clock (UTCTime)

import Domain.Book.Command (BookError (..))
import Domain.Book.Context (bookPoliciesDuring)
import Domain.Book.Effect (closingEvent)
import Domain.Book.Readiness (CheckInputs (..), emptyCheckInputs)
import Domain.Book.Reporting (readiness)
import Domain.Book.State
import Domain.Event
import Domain.Redaction.Concealment (isSameButForWording)
import Domain.Shared.Check
import Domain.Shared.DateRange (rangeEnd, rangeStart)
import Domain.Shared.Id (LineId (..))
import Domain.Shared.Ref (EntityRef (..))

import Domain.Assessment qualified as Assessment
import Domain.Asset qualified as Asset
import Domain.Clearing qualified as Clearing
import Domain.Closing qualified as Closing
import Domain.Decision qualified as Decision
import Domain.Fact qualified as Fact
import Domain.Ingestion qualified as Ingestion
import Domain.Ledger.Journal qualified as Journal
import Domain.Reconciliation qualified as Reconciliation
import Domain.Reporting qualified as Report


-- | 締めの本文にある検査の結果と承認で、締めの判断をやり直したときのイベント。報告は、本文の報告が示す基準の記録を使う。
redecideClosing
    :: BookState -> Closing.PeriodClose -> [DomainEvent] -> Either [BookError] [DomainEvent]
redecideClosing state close following = case (Closing.closeReports close, basis) of
    ([trial, balance, income], Just base) ->
        either (Left . map BookClosingError) (Right . map closingEvent) $
            Closing.decide
                (context base)
                (command (Closing.CloseReportIds trial balance income))
                (bookClosings state)
                (bookReports state)
    _ -> Left [MissingReportBase]
    where
        command ids = case Closing.closeTarget close of
            Closing.MonthlyPeriod period -> Closing.ClosePeriod i period ids acks
            Closing.AnnualPeriod year -> Closing.CloseYear i year ids acks
        i = Closing.closeId close
        acks = Closing.closeAcknowledgements close
        context base =
            Closing.ClosingContext
                (bookYears state)
                (Report.ReportContext (bookChart state) (bookLedger state) (bookYears state) base [])
                (const (Closing.closeChecks close))
                (`bookPoliciesDuring` state)
        basis =
            Report.reportAt . Report.finalizedSpec
                <$> listToMaybe
                    ( [ r
                      | ReportEvent (Report.ReportFinalized r) <- following
                      , Report.finalizedId r `elem` Closing.closeReports close
                      ]
                        <> [r | wanted <- Closing.closeReports close, Just r <- [Report.findReport wanted (bookReports state)]]
                    )


{- | やり直した判断と同じイベントか。報告は金額で比べる。科目の名称や並びは、並行して変わることがあり、
締めた範囲の金額を変えない。

自由記述は中身を比べない。取消や訂正は元の仕訳の摘要を写すが、書いた後でどちらかの値が抹消されうる。
-}
isSameEvent :: DomainEvent -> DomainEvent -> Bool
isSameEvent (ReportEvent (Report.ReportFinalized a)) (ReportEvent (Report.ReportFinalized b)) = Report.hasSameAmounts a b
isSameEvent a b = isSameButForWording a b


{- | 今の状態で検査し直したときの、締めを妨げる結果と、締めた人が見ていない、承認の要る該当事項。

比べるのは検査の番号ではなく該当事項で、指す記録の日付が締めた範囲の末日以前のものだけである。
証憑と保存要件の評価は月で区切らないので、どちらが後から変わっても、締めを断る理由にはならない。

原本ファイルの状態は渡さないので、その検査は未実施になる。`CHK-PRS-05`は帳簿と締めた時刻から再計算して、本文の結果と比べる。
-}
findUnseen :: UTCTime -> BookState -> BookState -> Closing.PeriodClose -> [CheckResult]
findUnseen at state atClosing close =
    preservationMismatch
        <> [ result
           | result <- results
           , isBlocking (checkStatus result)
                || (requiresAcknowledgement (checkStatus result) && isMissed result)
           ]
    where
        coverage = Closing.closeCoverage close
        results = checksFor state
        checksFor = readiness (emptyCheckInputs {checkedAt = Just at}) coverage
        recordedPreservation = find ((== "CHK-PRS-05") . checkId) (Closing.closeChecks close)
        currentPreservation = find ((== "CHK-PRS-05") . checkId) (checksFor atClosing)
        preservationMismatch = case (recordedPreservation, currentPreservation) of
            (Just recorded, Just current)
                | recorded /= current ->
                    [ if isBlocking (checkStatus current) || requiresAcknowledgement (checkStatus current)
                        then current
                        else recorded
                    ]
            (Nothing, Just current) -> [current]
            (Just recorded, Nothing) -> [recorded]
            _ -> []
        -- 検査そのものが本文にないなら、結果にかかわらず見ていない
        isMissed result = case find ((== checkId result) . checkId) (Closing.closeChecks close) of
            Nothing -> True
            Just seen -> any (\finding -> isDated finding && finding `notElem` checkFindings seen) (checkFindings result)
        isDated = \case
            Finding refs -> any (maybe False (<= rangeEnd coverage) . findDay state) refs
            TaxAssessmentFinding _ -> False
            TaxPeriodFinding _ -> False


-- | 記録がいつのものか。日付で期間に結び付かない記録（証憑・科目など）にはない。
findDay :: BookState -> EntityRef -> Maybe Day
findDay state = \case
    RefJournal i -> entryDay i
    RefLine (LineId i _) -> entryDay i
    RefFact i -> Fact.factDate <$> Fact.findFact i (bookFacts state)
    RefObservation i ->
        Ingestion.rowDate . Ingestion.observationNormalized
            <$> Ingestion.findObservation i (bookIngestion state)
    RefDecision i ->
        Decision.inputEffectiveOn . Decision.decisionInput <$> Decision.findDecision i (bookDecisions state)
    RefAssessment i -> Assessment.assessmentDay <$> Assessment.findAssessment i (bookAssessments state)
    RefClearing i -> Clearing.appliedOn <$> Clearing.findClearing i (bookClearing state)
    RefReconciliation i ->
        rangeStart . Reconciliation.reconciliationCoverage
            <$> Reconciliation.findReconciliation i (bookReconciliation state)
    RefResource i ->
        Asset.acquiredOn . Asset.resourceInput <$> Asset.findResource i (bookAssets state)
    RefReport i -> do
        saved <- Report.findReport i (bookReports state)
        pure case Report.reportRange (Report.finalizedSpec saved) of
            Report.AsOfDay day -> day
            Report.During range -> rangeEnd range
    _ -> Nothing
    where
        entryDay i = Journal.accountingDate <$> Journal.findEntry i (bookLedger state)
