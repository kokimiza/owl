{- | 参照の詰め替え：短縮 ID・仕訳明細・関連付けの対象と、応答に使う表示形式（Port）。

短縮 ID は既知の識別子の中から一意に解決し、候補が複数あれば曖昧として拒否する
（誤った記録を参照しない。CLAUDE.md §7）。応答の表示形式は、帳簿内の同種の識別子と
衝突する場合に限り桁を増やし、そのまま次のリクエストで解決できるようにする（UX-014, UX-015）。
-}
module Application.Port.Resolve.Reference
    ( resolveLegalRule
    , resolveEntry
    , resolveFact
    , resolveDecision
    , resolveEvidence
    , resolveClearing
    , resolveFactLink
    , resolveEvidenceLink
    , resolveWaiver
    , resolveObservation
    , resolveImport
    , resolveProfile
    , resolveReconciliation
    , resolveResource
    , resolveOffice
    , resolveStorage
    , resolveObligation
    , resolveContract
    , resolveCounterparty
    , resolveJournalTemplate
    , resolveRecurring
    , resolveDimension
    , resolveDimensionValue
    , displayDimensionIn
    , displayDimensionValueIn
    , displayDepartmentIn
    , findCounterpartyByIdOrName
    , resolveStatementItem
    , resolveReport
    , resolveAssessment
    , resolveTaxAssessment
    , resolveTaxReturn
    , resolveClose
    , resolveLine
    , resolveSubject
    , resolveNodeRef
    , resolveAccountAny
    , resolveSubaccountAny
    , resolveTxId
    , displayEntryIn
    , displayFactIn
    , displayDecisionIn
    , displayAssessmentIn
    , displayTaxAssessmentIn
    , displayTaxReturnIn
    , displayEvidenceIn
    , displayClearingIn
    , displayFactLinkIn
    , displayEvidenceLinkIn
    , displayWaiverIn
    , displayLineIn
    , displayCloseIn
    , displayReportIn
    , displayReconciliationIn
    , displayResourceIn
    , displayOfficeIn
    , displayStorageIn
    , displayObligationIn
    , displayContractIn
    , displayCounterpartyIn
    , displayJournalTemplateIn
    , displayRecurringIn
    , displayObservationIn
    , displayImportIn
    , displayProfile
    , resolveDeadlineKey
    , displayDeadlineKey
    )
where

import Application.Port.Resolve.Reference.Classification
import Application.Port.Resolve.Reference.Deadline
import Application.Port.Resolve.Reference.Ledger
import Application.Port.Resolve.Reference.Master
import Application.Port.Resolve.Reference.Source
import Application.Port.Resolve.Reference.Subject

