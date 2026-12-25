-- | 仕訳・判断・評価・消込・締め・報告版・税務判定の参照と表示形式（UX-015）。
module Application.Port.Resolve.Reference.Ledger
    ( resolveEntry
    , resolveDecision
    , resolveClearing
    , resolveReport
    , resolveAssessment
    , resolveTaxAssessment
    , resolveClose
    , resolveLine
    , displayCloseIn
    , displayReportIn
    , displayEntryIn
    , displayAssessmentIn
    , displayTaxAssessmentIn
    , displayDecisionIn
    , displayClearingIn
    , displayLineIn
    , closeIds
    , reportIds
    , entryIds
    , decisionIds
    , clearingIds
    )
where

import Data.Bifunctor (first)
import Data.Char (isDigit)
import Data.Text (Text)
import Text.Read (readMaybe)

import Data.Text qualified as T

import Application.Port.Resolve.Error
import Application.Port.Resolve.Reference.Among
import Domain.Clearing (ClearingId, ClearingState, clearingId, findAllClearings)
import Domain.Closing (CloseId, ClosingState, allCloses, closeId)
import Domain.Decision (DecisionId, DecisionState, allDecisions, decisionId)
import Domain.Ledger.Journal
    ( EntryId
    , LedgerState
    , entryId
    , findDraftEntries
    , findPostedEntries
    )
import Domain.Reporting (ReportId, ReportState, allReports, finalizedId)
import Domain.Shared.Id (LineId (..))
import Domain.Shared.IdResolution (displayIdAmong)
import Domain.Tax (TaxAssessmentId, TaxState, allTaxAssessments, taxAssessmentId)

import Domain.Assessment qualified as A


resolveEntry :: LedgerState -> Text -> Either [RequestError] EntryId
resolveEntry = resolveAmong . entryIds


resolveDecision :: DecisionState -> Text -> Either [RequestError] DecisionId
resolveDecision = resolveAmong . decisionIds


resolveClearing :: ClearingState -> Text -> Either [RequestError] ClearingId
resolveClearing = resolveAmong . clearingIds


resolveReport :: ReportState -> Text -> Either [RequestError] ReportId
resolveReport = resolveAmong . reportIds


resolveAssessment :: A.AssessmentState -> Text -> Either [RequestError] A.AssessmentId
resolveAssessment = resolveAmong . map A.assessmentId . A.allAssessments


resolveTaxAssessment :: TaxState -> Text -> Either [RequestError] TaxAssessmentId
resolveTaxAssessment = resolveAmong . map taxAssessmentId . allTaxAssessments


resolveClose :: ClosingState -> Text -> Either [RequestError] CloseId
resolveClose = resolveAmong . closeIds


{- | @JE-xxxxxxxx/n@ の形の仕訳明細の参照。明細が実在するかはドメインが判断する。
失敗の報告には、利用者が入力した文字列全体を使う。
-}
resolveLine :: LedgerState -> Text -> Either [RequestError] LineId
resolveLine ledger text = case T.breakOn "/" text of
    (entryText, rest)
        | Just n <- lineNumber (T.drop 1 rest) ->
            first (map (renameReference text)) (LineId <$> resolveEntry ledger entryText <*> pure n)
    _ -> Left [MalformedReference text]
    where
        lineNumber digits
            | not (T.null digits) && T.all isDigit digits = readMaybe (T.unpack digits)
            | otherwise = Nothing


displayCloseIn :: ClosingState -> CloseId -> Text
displayCloseIn = displayIdAmong . closeIds


displayReportIn :: ReportState -> ReportId -> Text
displayReportIn = displayIdAmong . reportIds


displayEntryIn :: LedgerState -> EntryId -> Text
displayEntryIn = displayIdAmong . entryIds


displayAssessmentIn :: A.AssessmentState -> A.AssessmentId -> Text
displayAssessmentIn = displayIdAmong . map A.assessmentId . A.allAssessments


displayTaxAssessmentIn :: TaxState -> TaxAssessmentId -> Text
displayTaxAssessmentIn = displayIdAmong . map taxAssessmentId . allTaxAssessments


displayDecisionIn :: DecisionState -> DecisionId -> Text
displayDecisionIn = displayIdAmong . decisionIds


displayClearingIn :: ClearingState -> ClearingId -> Text
displayClearingIn = displayIdAmong . clearingIds


{- | 'resolveLine' で解決できる @JE-xxxxxxxx/n@ の形。
| @displayLineIn ledger@ を一度作って使い回せば、仕訳の識別子の一覧は一度だけ作られる。
-}
displayLineIn :: LedgerState -> LineId -> Text
displayLineIn ledger = \(LineId entry n) -> shown entry <> "/" <> T.show n
    where
        shown = displayEntryIn ledger


closeIds :: ClosingState -> [CloseId]
closeIds = map closeId . allCloses


reportIds :: ReportState -> [ReportId]
reportIds = map finalizedId . allReports


entryIds :: LedgerState -> [EntryId]
entryIds ledger = map entryId (findDraftEntries ledger <> findPostedEntries ledger)


decisionIds :: DecisionState -> [DecisionId]
decisionIds = map decisionId . allDecisions


clearingIds :: ClearingState -> [ClearingId]
clearingIds = map clearingId . findAllClearings
