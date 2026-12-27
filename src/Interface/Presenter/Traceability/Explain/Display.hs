-- | 記録を、帳簿内で一意な表示形式の識別子にする（設計書 11.3）。
module Interface.Presenter.Traceability.Explain.Display
    ( displayNode
    )
where

import Data.Text (Text)

import Data.Text qualified as T

import Application.Port.Resolve.Reference
    ( displayAssessmentIn
    , displayClearingIn
    , displayCloseIn
    , displayContractIn
    , displayCounterpartyIn
    , displayDecisionIn
    , displayEntryIn
    , displayEvidenceIn
    , displayFactIn
    , displayImportIn
    , displayJournalTemplateIn
    , displayLineIn
    , displayObservationIn
    , displayOfficeIn
    , displayReconciliationIn
    , displayReportIn
    , displayResourceIn
    )
import Domain.Book
    ( BookState
    , bookAssessments
    , bookAssets
    , bookClearing
    , bookClosings
    , bookContracts
    , bookCounterparties
    , bookDecisions
    , bookEvidence
    , bookFacts
    , bookIngestion
    , bookJournalTemplates
    , bookLedger
    , bookOffices
    , bookReconciliation
    , bookReports
    )
import Domain.Shared.Id (displayId, displayPolicyRef)
import Domain.Shared.Ref (EntityRef (..))
import Query.Traceability


{- | 帳簿内で一意になる表示形式（UX-014・015）。@displayNode state@ を一度作って使い回す
（種類ごとの識別子の一覧を一度だけ作る。表示する行ごとに全件を集め直さない、設計書 12.4）。
-}
displayNode :: BookState -> NodeRef -> Text
displayNode state = display
    where
        display = \case
            FigureNode ref -> T.unwords [report (figureRefReport ref), figureRefKey ref]
            TemplateNodeRef i -> displayJournalTemplateIn (bookJournalTemplates state) i
            EntityNode ref -> case ref of
                RefEvidence i -> evidence i
                RefObservation i -> observation i
                RefFact i -> fact i
                RefPolicy policy -> displayPolicyRef policy
                RefAssessment i -> assessment i
                RefDecision i -> decision i
                RefJournal i -> entry i
                RefLine line -> lineOf line
                RefClearing i -> clearing i
                RefReconciliation i -> reconciliation i
                RefResource i -> resource i
                RefImport i -> importOf i
                RefAccount i -> displayId i
                RefClose i -> close i
                RefReport i -> report i
                RefOffice i -> office i
                RefCounterparty i -> counterparty i
                RefSubaccount i -> displayId i
                RefContract i -> displayContractIn (bookContracts state) i
        report = displayReportIn (bookReports state)
        evidence = displayEvidenceIn (bookEvidence state)
        observation = displayObservationIn (bookIngestion state)
        fact = displayFactIn (bookFacts state)
        assessment = displayAssessmentIn (bookAssessments state)
        decision = displayDecisionIn (bookDecisions state)
        entry = displayEntryIn (bookLedger state)
        lineOf = displayLineIn (bookLedger state)
        clearing = displayClearingIn (bookClearing state)
        reconciliation = displayReconciliationIn (bookReconciliation state)
        resource = displayResourceIn (bookAssets state)
        importOf = displayImportIn (bookIngestion state)
        close = displayCloseIn (bookClosings state)
        office = displayOfficeIn (bookOffices state)
        counterparty = displayCounterpartyIn (bookCounterparties state)
