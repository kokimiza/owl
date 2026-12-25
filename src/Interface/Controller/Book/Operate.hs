{- | 記録の操作のコマンド（設計書 11.2）の入口：帳簿を開き、ユースケースを一度だけ実行して確定した Tx を保存する。

締め・期間・固定資産・報告・消込・照合・マスタなど。業務規則は持たず、結果は応答の識別子（短縮 ID）で示す。
拒否は終了コード 1、帳簿を開けない・保存できないときは 4（設計書 11.6）。
-}
module Interface.Controller.Book.Operate
    ( runOperation
    )
where

import Data.Foldable (toList)
import Data.Maybe (isNothing)
import Data.Text (Text)
import Data.Time.Calendar (Day)
import Data.Time.LocalTime (getZonedTime, localDay, zonedTimeToLocalTime)
import Data.UUID.Types (UUID)

import Data.Map.Strict qualified as Map
import Data.Text qualified as T

import Application.Command.Assessment.ConfirmAssessment (confirmAssessment)
import Application.Command.Assessment.ProposeAssessment (proposeAssessment)
import Application.Command.Assessment.SupersedeAssessment (supersedeAssessment)
import Application.Command.Assessment.WithdrawAssessment (withdrawAssessment)
import Application.Command.Asset.DisposeAsset (disposeAsset)
import Application.Command.Asset.EstablishValuation (establishValuation)
import Application.Command.Asset.MarkAvailable (markAvailable)
import Application.Command.Asset.RegisterResource (registerResource)
import Application.Command.Asset.ReviseEstimate (reviseEstimate)
import Application.Command.Asset.RunDepreciation (runDepreciation)
import Application.Command.Book.ChangeBookSetting (changeBookSetting)
import Application.Command.Chart.AddAccount (addAccount)
import Application.Command.Chart.AddSubaccount (addSubaccount)
import Application.Command.Chart.ChangeSubaccount (changeSubaccount)
import Application.Command.Chart.DeactivateAccount (deactivateAccount)
import Application.Command.Chart.DeactivateSubaccount (deactivateSubaccount)
import Application.Command.Chart.MoveAccount (moveAccount)
import Application.Command.Chart.ReactivateAccount (reactivateAccount)
import Application.Command.Chart.ReactivateSubaccount (reactivateSubaccount)
import Application.Command.Chart.RenameAccount (renameAccount)
import Application.Command.Chart.SetSubaccountRequirement (setSubaccountRequirement)
import Application.Command.Clearing.CancelClearing (cancelClearing)
import Application.Command.Clearing.CorrectClearing (correctClearing)
import Application.Command.Clearing.RecordClearing (recordClearing)
import Application.Command.Closing.ClosePeriod (closePeriod)
import Application.Command.Closing.CloseYear (closeYear)
import Application.Command.Closing.ReopenClose (reopenClose)
import Application.Command.Compliance.ClassifyEvidence (classifyEvidence)
import Application.Command.Compliance.DeclarePractice (declarePractice)
import Application.Command.Compliance.EstablishObligation (establishObligation)
import Application.Command.Compliance.ReassessCompliance (reassessCompliance)
import Application.Command.Compliance.RecalculateRetention (recalculateRetention)
import Application.Command.Compliance.RecordPreservation (recordPreservation)
import Application.Command.Compliance.ReleaseObligation (releaseObligation)
import Application.Command.Decision.ConfirmDecision (confirmDecision)
import Application.Command.Decision.ProposeDecision (proposeDecision)
import Application.Command.Decision.RecordDecision (recordDecision)
import Application.Command.Decision.SupersedeDecision (supersedeDecision)
import Application.Command.Decision.WithdrawProposal (withdrawProposal)
import Application.Command.Env (CommandEnv, Committed)
import Application.Command.Error (AppError)
import Application.Command.Evidence.ChangeEvidenceCounterparty (changeEvidenceCounterparty)
import Application.Command.Evidence.ConfirmDocumentFields (confirmDocumentFields)
import Application.Command.Evidence.LinkEvidence (linkEvidence)
import Application.Command.Evidence.RevokeWaiver (revokeWaiver)
import Application.Command.Evidence.SupersedeEvidence (supersedeEvidence)
import Application.Command.Evidence.UnlinkEvidence (unlinkEvidence)
import Application.Command.Evidence.WaiveEvidence (waiveEvidence)
import Application.Command.Evidence.WithdrawEvidence (withdrawEvidence)
import Application.Command.Fact.ConfirmFact (confirmFact)
import Application.Command.Fact.DiscardDraftFact (discardDraftFact)
import Application.Command.Fact.EditDraftFact (editDraftFact)
import Application.Command.Fact.LinkFacts (linkFacts)
import Application.Command.Fact.RetractFact (retractFact)
import Application.Command.Fact.ReviseFact (reviseFact)
import Application.Command.Fact.RevokeFactLink (revokeFactLink)
import Application.Command.Ingestion.DefineImportProfile (defineImportProfile)
import Application.Command.Ingestion.IdentifyObservation (identifyObservation)
import Application.Command.Ingestion.IgnoreObservation (ignoreObservation)
import Application.Command.Ingestion.MarkDuplicate (markDuplicate)
import Application.Command.Ingestion.RejectCandidate (rejectCandidate)
import Application.Command.Ingestion.RelinkObservation (relinkObservation)
import Application.Command.Ingestion.UnresolveObservation (unresolveObservation)
import Application.Command.Journal.AddJournalLine (addJournalLine)
import Application.Command.Journal.CreateDraftJournal (createDraftJournal)
import Application.Command.Journal.DiscardDraftJournal (discardDraftJournal)
import Application.Command.Journal.EditJournalHeader (editJournalHeader)
import Application.Command.Journal.EditJournalLine (editJournalLine)
import Application.Command.Journal.PostJournal (postJournal)
import Application.Command.Journal.PostValidDrafts (postValidDrafts)
import Application.Command.Journal.RemoveJournalLine (removeJournalLine)
import Application.Command.Journal.ReverseJournal (reverseJournal)
import Application.Command.Management.ChangeRecurringAmount (changeRecurringAmount)
import Application.Command.Management.DraftDueOccurrences (draftDueOccurrences)
import Application.Command.Management.DraftDueReversals (draftDueReversals)
import Application.Command.Management.DraftOccurrence (draftOccurrence)
import Application.Command.Management.DraftReversal (draftReversal)
import Application.Command.Management.RegisterRecurring (registerRecurring)
import Application.Command.Management.StopRecurring (stopRecurring)
import Application.Command.Management.WithdrawReversal (withdrawReversal)
import Application.Command.Master.ApplyJournalTemplate (applyJournalTemplate)
import Application.Command.Master.ChangeCounterparty (changeCounterparty)
import Application.Command.Master.ChangeJournalTemplate (changeJournalTemplate)
import Application.Command.Master.ChangeOffice (changeOffice)
import Application.Command.Master.CloseOffice (closeOffice)
import Application.Command.Master.DeactivateCounterparty (deactivateCounterparty)
import Application.Command.Master.DeactivateJournalTemplate (deactivateJournalTemplate)
import Application.Command.Master.ReactivateCounterparty (reactivateCounterparty)
import Application.Command.Master.ReactivateJournalTemplate (reactivateJournalTemplate)
import Application.Command.Master.RegisterCounterparty (registerCounterparty)
import Application.Command.Master.RegisterJournalTemplate (registerJournalTemplate)
import Application.Command.Master.RegisterOffice (registerOffice)
import Application.Command.Master.SetPrimaryOffice (setPrimaryOffice)
import Application.Command.Period.AddFiscalYear (addFiscalYear)
import Application.Command.Policy.AdoptPolicyVersion (adoptPolicyVersion)
import Application.Command.Reconciliation.ConfirmReconciliation (confirmReconciliation)
import Application.Command.Reconciliation.JustifyDifference (justifyDifference)
import Application.Command.Reconciliation.PairItems (pairItems)
import Application.Command.Reconciliation.StartReconciliation (startReconciliation)
import Application.Command.Reconciliation.UnpairItems (unpairItems)
import Application.Command.Reporting.AmendReport (amendReport)
import Application.Command.Reporting.ApproveReport (approveReport)
import Application.Command.Reporting.FinalizeReport (finalizeReport)
import Application.Command.Reporting.IssueReport (issueReport)
import Application.Command.Tax.AssessTax (assessTax)
import Application.Command.Tax.ReassessTax (reassessTax)
import Application.Command.Taxpayer.CorrectPeriodProfile (correctPeriodProfile)
import Application.Command.Taxpayer.RecordPeriodProfile (recordPeriodProfile)
import Application.Command.Taxpayer.RegisterTaxpayer (registerTaxpayer)
import Application.Command.Taxpayer.SelectConsumptionTaxMethod (selectConsumptionTaxMethod)
import Application.Port.Assessment.ConfirmAssessment (ConfirmAssessmentResponse (..))
import Application.Port.Assessment.ProposeAssessment (ProposeAssessmentResponse (..))
import Application.Port.Assessment.SupersedeAssessment (SupersedeAssessmentResponse (..))
import Application.Port.Assessment.WithdrawAssessment (WithdrawAssessmentResponse (..))
import Application.Port.Asset.DisposeAsset (DisposeAssetResponse (..))
import Application.Port.Asset.EstablishValuation (EstablishValuationResponse (..))
import Application.Port.Asset.MarkAvailable (MarkAvailableResponse (..))
import Application.Port.Asset.RegisterResource (RegisterResourceResponse (..))
import Application.Port.Asset.ReviseEstimate (ReviseEstimateResponse (..))
import Application.Port.Asset.RunDepreciation (DepreciationEntry (..), RunDepreciationResponse (..))
import Application.Port.Book.ChangeBookSetting (ChangeBookSettingResponse (..))
import Application.Port.Chart.AddAccount (AddAccountResponse (..))
import Application.Port.Chart.AddSubaccount (AddSubaccountResponse (..))
import Application.Port.Chart.ChangeSubaccount (ChangeSubaccountResponse (..))
import Application.Port.Chart.DeactivateAccount (DeactivateAccountResponse (..))
import Application.Port.Chart.DeactivateSubaccount (DeactivateSubaccountResponse (..))
import Application.Port.Chart.MoveAccount (MoveAccountResponse (..))
import Application.Port.Chart.ReactivateAccount (ReactivateAccountResponse (..))
import Application.Port.Chart.ReactivateSubaccount (ReactivateSubaccountResponse (..))
import Application.Port.Chart.RenameAccount (RenameAccountResponse (..))
import Application.Port.Chart.SetSubaccountRequirement (SetSubaccountRequirementResponse (..))
import Application.Port.Clearing.CancelClearing (CancelClearingResponse (..))
import Application.Port.Clearing.CorrectClearing (CorrectClearingResponse (..))
import Application.Port.Clearing.RecordClearing (RecordClearingResponse (..))
import Application.Port.Closing.ClosePeriod (ClosePeriodResponse (..))
import Application.Port.Closing.CloseYear (CloseYearResponse (..))
import Application.Port.Closing.ReopenClose (ReopenCloseResponse (..))
import Application.Port.Compliance.ClassifyEvidence (ClassifyEvidenceResponse (..))
import Application.Port.Compliance.DeclarePractice (DeclarePracticeResponse (..))
import Application.Port.Compliance.EstablishObligation (EstablishObligationResponse (..))
import Application.Port.Compliance.ReassessCompliance (ReassessComplianceResponse (..))
import Application.Port.Compliance.RecalculateRetention (RecalculateRetentionResponse (..))
import Application.Port.Compliance.RecordPreservation (RecordPreservationResponse (..))
import Application.Port.Compliance.ReleaseObligation (ReleaseObligationResponse (..))
import Application.Port.Decision.ConfirmDecision (ConfirmDecisionResponse (..))
import Application.Port.Decision.ProposeDecision (ProposeDecisionResponse (..))
import Application.Port.Decision.RecordDecision (RecordDecisionResponse (..))
import Application.Port.Decision.SupersedeDecision (SupersedeDecisionResponse (..))
import Application.Port.Decision.WithdrawProposal (WithdrawProposalResponse (..))
import Application.Port.Evidence.ChangeEvidenceCounterparty
    ( ChangeEvidenceCounterpartyResponse (..)
    )
import Application.Port.Evidence.ConfirmDocumentFields (ConfirmDocumentFieldsResponse (..))
import Application.Port.Evidence.LinkEvidence (LinkEvidenceResponse (..))
import Application.Port.Evidence.RevokeWaiver (RevokeWaiverResponse (..))
import Application.Port.Evidence.SupersedeEvidence (SupersedeEvidenceResponse (..))
import Application.Port.Evidence.UnlinkEvidence (UnlinkEvidenceResponse (..))
import Application.Port.Evidence.WaiveEvidence (WaiveEvidenceResponse (..))
import Application.Port.Evidence.WithdrawEvidence (WithdrawEvidenceResponse (..))
import Application.Port.Fact.ConfirmFact (ConfirmFactResponse (..))
import Application.Port.Fact.DiscardDraftFact (DiscardDraftFactResponse (..))
import Application.Port.Fact.EditDraftFact (EditDraftFactResponse (..))
import Application.Port.Fact.LinkFacts (LinkFactsResponse (..))
import Application.Port.Fact.RetractFact (RetractFactResponse (..))
import Application.Port.Fact.ReviseFact (ReviseFactResponse (..))
import Application.Port.Fact.RevokeFactLink (RevokeFactLinkResponse (..))
import Application.Port.Ingestion.DefineImportProfile (DefineImportProfileResponse (..))
import Application.Port.Ingestion.IdentifyObservation (IdentifyObservationResponse (..))
import Application.Port.Ingestion.IgnoreObservation (IgnoreObservationResponse (..))
import Application.Port.Ingestion.ImportStatement (ImportStatementResponse (..))
import Application.Port.Ingestion.MarkDuplicate (MarkDuplicateResponse (..))
import Application.Port.Ingestion.RejectCandidate (RejectCandidateResponse (..))
import Application.Port.Ingestion.RelinkObservation (RelinkObservationResponse (..))
import Application.Port.Ingestion.UnresolveObservation (UnresolveObservationResponse (..))
import Application.Port.Journal.AddJournalLine (AddJournalLineResponse (..))
import Application.Port.Journal.CreateDraftJournal (CreateDraftJournalResponse (..))
import Application.Port.Journal.DiscardDraftJournal (DiscardDraftJournalResponse (..))
import Application.Port.Journal.EditJournalHeader (EditJournalHeaderResponse (..))
import Application.Port.Journal.EditJournalLine (EditJournalLineResponse (..))
import Application.Port.Journal.PostJournal (PostJournalResponse (..))
import Application.Port.Journal.PostValidDrafts (PostValidDraftsResponse (..))
import Application.Port.Journal.RemoveJournalLine (RemoveJournalLineResponse (..))
import Application.Port.Journal.ReverseJournal (ReverseJournalResponse (..))
import Application.Port.Management.ChangeRecurringAmount (responseRepriced)
import Application.Port.Management.DraftDueOccurrences (responseDueEntries, responseWithoutAmount)
import Application.Port.Management.DraftDueReversals
    ( responsePeriodNotOpen
    , responseReversalEntries
    )
import Application.Port.Management.DraftOccurrence (responseOccurrenceEntry)
import Application.Port.Management.DraftReversal (responseReversalEntry)
import Application.Port.Management.RegisterRecurring (responseRecurring)
import Application.Port.Management.StopRecurring (responseStopped)
import Application.Port.Management.WithdrawReversal (responseWithdrawnFrom)
import Application.Port.Master.ApplyJournalTemplate (ApplyJournalTemplateResponse (..))
import Application.Port.Master.ChangeCounterparty (ChangeCounterpartyResponse (..))
import Application.Port.Master.ChangeJournalTemplate (ChangeJournalTemplateResponse (..))
import Application.Port.Master.ChangeOffice (ChangeOfficeResponse (..))
import Application.Port.Master.CloseOffice (CloseOfficeResponse (..))
import Application.Port.Master.DeactivateCounterparty (DeactivateCounterpartyResponse (..))
import Application.Port.Master.DeactivateJournalTemplate (DeactivateJournalTemplateResponse (..))
import Application.Port.Master.ReactivateCounterparty (ReactivateCounterpartyResponse (..))
import Application.Port.Master.ReactivateJournalTemplate (ReactivateJournalTemplateResponse (..))
import Application.Port.Master.RegisterCounterparty (RegisterCounterpartyResponse (..))
import Application.Port.Master.RegisterJournalTemplate (RegisterJournalTemplateResponse (..))
import Application.Port.Master.RegisterOffice (RegisterOfficeResponse (..))
import Application.Port.Master.SetPrimaryOffice (SetPrimaryOfficeResponse (..))
import Application.Port.Period.AddFiscalYear (AddFiscalYearResponse (..))
import Application.Port.Policy.AdoptPolicyVersion (AdoptPolicyVersionResponse (..))
import Application.Port.Reconciliation.ConfirmReconciliation (ConfirmReconciliationResponse (..))
import Application.Port.Reconciliation.JustifyDifference (JustifyDifferenceResponse (..))
import Application.Port.Reconciliation.PairItems (PairItemsResponse (..))
import Application.Port.Reconciliation.StartReconciliation (StartReconciliationResponse (..))
import Application.Port.Reconciliation.UnpairItems (UnpairItemsResponse (..))
import Application.Port.Reporting.AmendReport (AmendReportResponse (..))
import Application.Port.Reporting.ApproveReport (ApproveReportResponse (..))
import Application.Port.Reporting.FinalizeReport (FinalizeReportResponse (..))
import Application.Port.Reporting.IssueReport (IssueReportResponse (..))
import Application.Port.Resolve.Input (PeriodProfileResponse (..))
import Application.Port.Tax.AssessTax (AssessTaxResponse (..))
import Application.Port.Tax.ReassessTax (ReassessTaxResponse (..))
import Application.Port.Taxpayer.RegisterTaxpayer (RegisterTaxpayerResponse (..))
import Application.Port.Taxpayer.SelectConsumptionTaxMethod
    ( SelectConsumptionTaxMethodResponse (..)
    )
import Domain.Book (BookState)
import Domain.Ingestion (ImportResult (..))
import Infrastructure.OpenBook
import Interface.Catalog.Cli.Operation
    ( Done (..)
    , doneText
    , draftsRemainingText
    , importCountsText
    , noBookText
    , statementUnreadableText
    )
import Interface.Catalog.Cli.Originals (complianceText)
import Interface.Catalog.Language (Language)
import Interface.Catalog.Management.Recurring (showWithoutAmount)
import Interface.Catalog.Management.Reversal (sayPeriodNotOpen)
import Interface.Cli (Subject)
import Interface.Cli.Operation
    ( Operation (..)
    , transactionOption
    )
import Interface.Controller.Subject (openAs)
import Interface.Controller.Transaction.RecordTransaction
    ( TransactionField
    , transactionFields
    , transactionUseCase
    )
import Interface.Presenter.Book.Listing (presentRetention)
import Interface.Presenter.Book.Maintenance (Outcome (..))
import Interface.Presenter.Failure (labelsFor, presentFailure, presentFieldErrors)
import Interface.Presenter.Notice (Notice (..), Tone (..))
import Interface.Presenter.Tax.Assessment (presentTaxOutcome)
import Interface.Presenter.Taxpayer.Method (presentEligibility)
import Interface.Presenter.Transaction.RecordTransaction (presentRecorded)
import Query.PreservationView (RetentionRow (..))


-- | 操作の進め方：画面と同じ入力欄の値・一つのユースケース・明細のファイルの取込（ファイルを読む外殻が要る）。
data Step
    = Fields [(TransactionField, Text)]
    | Pure Write
    | Statement FilePath Text Text (Maybe (Day, Day))


-- | 一つのユースケースと、その応答から示す識別子と、確定後の帳簿から添える行。
data Write
    = forall r. Write
        (CommandEnv -> BookState -> Either AppError (Committed r))
        Done
        (r -> [Text])
        (BookState -> r -> [Text])


runOperation :: Language -> Subject -> KeyStore -> UUID -> FilePath -> Operation -> IO Outcome
runOperation lang subject keys peer root operation =
    openAs lang subject keys peer root >>= \case
        Left outcome -> pure outcome
        Right book
            | isNothing (openedRepository book) -> pure (Outcome (Notice Failed [noBookText lang]) 4)
            | otherwise -> case writeOf lang operation of
                Fields given -> do
                    today <- localDay . zonedTimeToLocalTime <$> getZonedTime
                    case transactionUseCase (Map.fromList given <> Map.fromList (transactionFields today)) of
                        Left problems -> pure (Outcome (presentFieldErrors lang (T.pack . transactionOption) problems) 2)
                        Right useCase -> commit book useCase (\_ response -> presentRecorded lang response)
                Pure (Write useCase done shown more) ->
                    commit book useCase $ \saved response ->
                        Notice Succeeded (doneText lang done (shown response) : more saved response)
                Statement file profile account coverage ->
                    importStatementFile book file profile account coverage >>= \case
                        Left (StatementUnreadable path) ->
                            pure (Outcome (Notice Failed [statementUnreadableText lang (T.pack path)]) 4)
                        Left (StatementRefused failure) -> pure (refusedOutcome book failure)
                        Right (_, response) ->
                            pure (Outcome (Notice Succeeded (importedLines response)) 0)
    where
        commit
            :: forall r
             . OpenBook
            -> (CommandEnv -> BookState -> Either AppError (Committed r))
            -> (BookState -> r -> Notice)
            -> IO Outcome
        commit book useCase present =
            runUseCase book useCase >>= \case
                Left failure -> pure (refusedOutcome book failure)
                Right (saved, response) -> pure (Outcome (present (openedState saved) response) 0)
        refusedOutcome book failure =
            Outcome (presentFailure lang (labelsFor (openedState book)) failure) $ case failure of
                NotSaved _ -> 4
                _ -> 1
        importedLines response =
            let
                ImportResult rows new duplicates review failed _ = responseImportResult response
            in
                [ doneText lang StatementImported [responseImport response, responseImportEvidence response]
                , importCountsText lang rows new duplicates review failed
                ]


-- | 取引の記録は画面の入力欄と同じ読み方をするので、欄の値のまま返す。
writeOf :: Language -> Operation -> Step
writeOf lang = \case
    ClosePeriodOp r ->
        Pure $ Write (with closePeriod r) Closed (\x -> responseClose x : responseCloseReports x) none
    CloseYearOp r ->
        Pure $
            Write (with closeYear r) YearClosed (\x -> responseYearClose x : responseYearCloseReports x) none
    ReopenCloseOp r -> Pure $ Write (with reopenClose r) Reopened (pure . responseReopenedClose) none
    AddFiscalYearOp r -> Pure $ Write (with addFiscalYear r) YearAdded (pure . responseFiscalYear) none
    RegisterResourceOp r -> Pure $ Write (with registerResource r) ResourceRegistered (pure . responseResource) none
    MarkAvailableOp r -> Pure $ Write (with markAvailable r) Available (pure . responseAvailableResource) none
    EstablishValuationOp r ->
        Pure $
            Write
                (with establishValuation r)
                Valued
                (\x -> [responseValuedResource x, responseEstimateDecision x])
                none
    ReviseEstimateOp r ->
        Pure $
            Write
                (with reviseEstimate r)
                Revised
                (\x -> [responseRevisedResource x, responseRevisionDecision x])
                none
    RunDepreciationOp r ->
        Pure $
            Write
                (with runDepreciation r)
                Depreciated
                (concatMap (\d -> [depreciatedResource d, depreciationEntry d]) . responseDepreciations)
                none
    DisposeAssetOp r ->
        Pure $
            Write
                (with disposeAsset r)
                Disposed
                (\x -> [responseDisposedResource x, responseDisposalDecision x, responseDisposalEntry x])
                none
    FinalizeReportOp r -> Pure $ Write (with finalizeReport r) Finalized (pure . responseReport) none
    ApproveReportOp r -> Pure $ Write (with approveReport r) Approved (\(ApproveReportResponse i) -> [i]) none
    IssueReportOp r -> Pure $ Write (with issueReport r) Issued (\(IssueReportResponse i) -> [i]) none
    RecordClearingOp r -> Pure $ Write (with recordClearing r) Cleared (pure . responseClearing) none
    CancelClearingOp r -> Pure $ Write (with cancelClearing r) ClearingCancelled (pure . responseCancelledClearing) none
    CorrectClearingOp r ->
        Pure $
            Write
                (with correctClearing r)
                ClearingCorrected
                (\x -> [responseCorrectedClearing x, responseCorrectingClearing x])
                none
    StartReconciliationOp r ->
        Pure $ Write (with startReconciliation r) ReconciliationStarted (pure . responseReconciliation) none
    PairItemsOp r -> Pure $ Write (with pairItems r) Paired (pure . responsePairedReconciliation) none
    UnpairItemsOp r -> Pure $ Write (with unpairItems r) Unpaired (pure . responseUnpairedReconciliation) none
    JustifyDifferenceOp r -> Pure $ Write (with justifyDifference r) Justified (pure . responseJustifiedReconciliation) none
    ConfirmReconciliationOp r ->
        Pure $
            Write
                (with confirmReconciliation r)
                ReconciliationConfirmed
                (pure . responseConfirmedReconciliation)
                none
    RegisterTaxpayerOp r -> Pure $ Write (with registerTaxpayer r) TaxpayerRegistered (pure . responseTaxpayer) none
    RecordPeriodProfileOp r -> Pure $ Write (with recordPeriodProfile r) ProfileRecorded (pure . responsePeriod) none
    CorrectPeriodProfileOp r -> Pure $ Write (with correctPeriodProfile r) ProfileCorrected (pure . responsePeriod) none
    SelectConsumptionTaxMethodOp r ->
        Pure $
            Write
                (with selectConsumptionTaxMethod r)
                MethodSelected
                (pure . responseMethodPeriod)
                (\state response -> presentEligibility lang state (responseEligibility response))
    AssessTaxOp r ->
        Pure $
            Write
                (with assessTax r)
                TaxAssessed
                (pure . responseTaxAssessment)
                (\state x -> presentTaxOutcome lang state (responseTaxAssessment x))
    ReassessTaxOp r ->
        Pure $
            Write
                (with reassessTax r)
                TaxReassessed
                (\x -> [responseTaxReassessment x, responseReplacedTaxAssessment x])
                (\state x -> presentTaxOutcome lang state (responseTaxReassessment x))
    ConfirmFactOp r -> Pure $ Write (with confirmFact r) FactConfirmed (pure . responseConfirmedFact) none
    DiscardDraftFactOp r -> Pure $ Write (with discardDraftFact r) FactDiscarded (pure . responseDiscardedFact) none
    RetractFactOp r ->
        Pure $
            Write
                (with retractFact r)
                FactRetracted
                (\x -> responseRetractedFact x : responseRetractStaleDecisions x)
                none
    LinkFactsOp r -> Pure $ Write (with linkFacts r) FactsLinked (pure . responseFactLink) none
    RevokeFactLinkOp r -> Pure $ Write (with revokeFactLink r) FactLinkRevoked (pure . responseRevokedFactLink) none
    IdentifyObservationOp r ->
        Pure $
            Write (with identifyObservation r) ObservationIdentified (pure . responseIdentifiedObservation) none
    RejectCandidateOp r ->
        Pure $ Write (with rejectCandidate r) CandidateRejected (pure . responseRejectingObservation) none
    MarkDuplicateOp r -> Pure $ Write (with markDuplicate r) DuplicateMarked (pure . responseDuplicateObservation) none
    IgnoreObservationOp r ->
        Pure $ Write (with ignoreObservation r) ObservationIgnored (pure . responseIgnoredObservation) none
    UnresolveObservationOp r ->
        Pure $
            Write
                (with unresolveObservation r)
                ObservationUnresolved
                (pure . responseUnresolvedObservation)
                none
    LinkEvidenceOp r -> Pure $ Write (with linkEvidence r) EvidenceLinked (pure . responseLink) none
    UnlinkEvidenceOp r -> Pure $ Write (with unlinkEvidence r) EvidenceUnlinked (pure . responseUnlinkedLink) none
    SupersedeEvidenceOp r ->
        Pure $ Write (with supersedeEvidence r) EvidenceSuperseded (pure . responseSupersededEvidence) none
    WithdrawEvidenceOp r -> Pure $ Write (with withdrawEvidence r) EvidenceWithdrawn (pure . responseWithdrawnEvidence) none
    WaiveEvidenceOp r -> Pure $ Write (with waiveEvidence r) EvidenceWaived (pure . responseWaiver) none
    RevokeWaiverOp r -> Pure $ Write (with revokeWaiver r) WaiverRevoked (pure . responseRevokedWaiver) none
    ChangeEvidenceCounterpartyOp r ->
        Pure $
            Write
                (with changeEvidenceCounterparty r)
                EvidenceCounterpartyChanged
                (pure . responseEvidenceCounterparty)
                none
    CreateDraftJournalOp r -> Pure $ Write (with createDraftJournal r) DraftCreated (pure . responseDraftEntry) none
    EditJournalHeaderOp r -> Pure $ Write (with editJournalHeader r) HeaderEdited (pure . responseEditedEntry) none
    AddJournalLineOp r -> Pure $ Write (with addJournalLine r) LineAdded (pure . responseAddedLine) none
    EditJournalLineOp r -> Pure $ Write (with editJournalLine r) LineEdited (pure . responseEditedLine) none
    RemoveJournalLineOp r -> Pure $ Write (with removeJournalLine r) LineRemoved (pure . responseRemovedLine) none
    DiscardDraftJournalOp r -> Pure $ Write (with discardDraftJournal r) DraftDiscarded (pure . responseDiscardedEntry) none
    PostJournalOp r -> Pure $ Write (with postJournal r) Posted (pure . responsePostedEntry) none
    ReverseJournalOp r ->
        Pure $
            Write
                (with reverseJournal r)
                Reversed
                (\x -> responseReversal x : responseCancelledClearings x)
                none
    ConfirmDecisionOp r ->
        Pure $
            Write
                (with confirmDecision r)
                DecisionConfirmed
                (\x -> responseConfirmedDecision x : toList (responseConfirmedEntry x))
                none
    WithdrawProposalOp r -> Pure $ Write (with withdrawProposal r) ProposalWithdrawn (pure . responseWithdrawnDecision) none
    ConfirmAssessmentOp r ->
        Pure $
            Write (with confirmAssessment r) AssessmentConfirmed (pure . responseConfirmedAssessment) none
    WithdrawAssessmentOp r ->
        Pure $
            Write (with withdrawAssessment r) AssessmentWithdrawn (pure . responseWithdrawnAssessment) none
    RecordTransactionOp given -> Fields given
    DefineImportProfileOp r -> Pure $ Write (with defineImportProfile r) ProfileDefined (pure . responseProfile) none
    ImportStatementOp file profile account coverage -> Statement file profile account coverage
    EditDraftFactOp r -> Pure $ Write (with editDraftFact r) FactEdited (pure . responseEditedFact) none
    ReviseFactOp r ->
        Pure $
            Write (with reviseFact r) FactRevised (\x -> responseRevisedFact x : responseStaleDecisions x) none
    RecordDecisionOp r ->
        Pure $
            Write
                (with recordDecision r)
                DecisionRecorded
                (\x -> responseRecordedDecision x : toList (responseRecordedEntry x))
                none
    ProposeDecisionOp r -> Pure $ Write (with proposeDecision r) DecisionProposed (pure . responseProposedDecision) none
    SupersedeDecisionOp r ->
        Pure $
            Write
                (with supersedeDecision r)
                DecisionSuperseded
                (\x -> responseSupersedingDecision x : toList (responseSupersedingEntry x))
                none
    ProposeAssessmentOp r ->
        Pure $ Write (with proposeAssessment r) AssessmentProposed (pure . responseProposedAssessment) none
    SupersedeAssessmentOp r ->
        Pure $
            Write (with supersedeAssessment r) AssessmentSuperseded (pure . responseSupersedingAssessment) none
    AdoptPolicyVersionOp r -> Pure $ Write (with adoptPolicyVersion r) PolicyAdopted (pure . responsePolicyVersion) none
    AmendReportOp r -> Pure $ Write (with amendReport r) ReportAmended (pure . responseAmendedReport) none
    ConfirmDocumentFieldsOp r ->
        Pure $ Write (with confirmDocumentFields r) FieldsConfirmed (pure . responseConfirmedEvidence) none
    ChangeBookSettingOp r -> Pure $ Write (with changeBookSetting r) BookSettingChanged (pure . responseBookName) none
    AddAccountOp r -> Pure $ Write (with addAccount r) AccountAdded (pure . responseAccountCode) none
    RenameAccountOp r -> Pure $ Write (with renameAccount r) AccountRenamed (pure . responseRenamedCode) none
    MoveAccountOp r -> Pure $ Write (with moveAccount r) AccountMoved (pure . responseMovedCode) none
    DeactivateAccountOp r ->
        Pure $
            Write (with deactivateAccount r) AccountDeactivated (\(DeactivateAccountResponse c) -> [c]) none
    ReactivateAccountOp r ->
        Pure $
            Write (with reactivateAccount r) AccountReactivated (\(ReactivateAccountResponse c) -> [c]) none
    AddSubaccountOp r -> Pure $ Write (with addSubaccount r) SubaccountAdded (pure . responseSubaccountCode) none
    ChangeSubaccountOp r -> Pure $ Write (with changeSubaccount r) SubaccountChanged (pure . responseChangedCode) none
    DeactivateSubaccountOp r ->
        Pure $
            Write
                (with deactivateSubaccount r)
                SubaccountDeactivated
                (\(DeactivateSubaccountResponse c) -> [c])
                none
    ReactivateSubaccountOp r ->
        Pure $
            Write
                (with reactivateSubaccount r)
                SubaccountReactivated
                (\(ReactivateSubaccountResponse c) -> [c])
                none
    SetSubaccountRequirementOp r ->
        Pure $
            Write
                (with setSubaccountRequirement r)
                SubaccountRequirementSet
                (pure . responseRequirementAccount)
                none
    RegisterOfficeOp r -> Pure $ Write (with registerOffice r) OfficeRegistered (pure . responseOffice) none
    ChangeOfficeOp r -> Pure $ Write (with changeOffice r) OfficeChanged (pure . responseChangedOffice) none
    SetPrimaryOfficeOp r -> Pure $ Write (with setPrimaryOffice r) OfficePrimarySet (pure . responsePrimaryOffice) none
    CloseOfficeOp r -> Pure $ Write (with closeOffice r) OfficeClosed (pure . responseClosedOffice) none
    RegisterCounterpartyOp r ->
        Pure $ Write (with registerCounterparty r) CounterpartyRegistered (pure . responseCounterparty) none
    ChangeCounterpartyOp r ->
        Pure $
            Write (with changeCounterparty r) CounterpartyChanged (pure . responseChangedCounterparty) none
    DeactivateCounterpartyOp r ->
        Pure $
            Write (with deactivateCounterparty r) CounterpartyDeactivated (pure . responseDeactivated) none
    ReactivateCounterpartyOp r ->
        Pure $
            Write (with reactivateCounterparty r) CounterpartyReactivated (pure . responseReactivated) none
    RegisterJournalTemplateOp r ->
        Pure $
            Write (with registerJournalTemplate r) TemplateRegistered (pure . responseJournalTemplate) none
    ChangeJournalTemplateOp r ->
        Pure $
            Write (with changeJournalTemplate r) TemplateChanged (pure . responseChangedJournalTemplate) none
    DeactivateJournalTemplateOp r ->
        Pure $
            Write
                (with deactivateJournalTemplate r)
                TemplateDeactivated
                (pure . responseDeactivatedJournalTemplate)
                none
    ReactivateJournalTemplateOp r ->
        Pure $
            Write
                (with reactivateJournalTemplate r)
                TemplateReactivated
                (pure . responseReactivatedJournalTemplate)
                none
    ApplyJournalTemplateOp r ->
        Pure $ Write (with applyJournalTemplate r) TemplateApplied (pure . responseTemplateDraftEntry) none
    RegisterRecurringOp r ->
        Pure $ Write (with registerRecurring r) RecurringAdded (pure . responseRecurring) none
    ChangeRecurringAmountOp r ->
        Pure $ Write (with changeRecurringAmount r) RecurringRepriced (pure . responseRepriced) none
    StopRecurringOp r -> Pure $ Write (with stopRecurring r) RecurringEnded (pure . responseStopped) none
    DraftOccurrenceOp r ->
        Pure $ Write (with draftOccurrence r) OccurrenceDrafted (pure . responseOccurrenceEntry) none
    DraftDueOccurrencesOp r ->
        Pure $
            Write
                (with draftDueOccurrences r)
                OccurrenceDrafted
                responseDueEntries
                (\_ x -> [showWithoutAmount lang (T.show day) i | (i, day) <- responseWithoutAmount x])
    DraftReversalOp r ->
        Pure $ Write (with draftReversal r) OccurrenceDrafted (pure . responseReversalEntry) none
    DraftDueReversalsOp ->
        Pure $
            Write
                draftDueReversals
                OccurrenceDrafted
                responseReversalEntries
                (\_ x -> [sayPeriodNotOpen lang (T.show day) i | (i, day) <- responsePeriodNotOpen x])
    WithdrawReversalOp r ->
        Pure $ Write (with withdrawReversal r) PlanWithdrawn (pure . responseWithdrawnFrom) none
    PostValidDraftsOp r ->
        Pure $
            Write
                (with postValidDrafts r)
                DraftsPosted
                responsePostedDrafts
                ( \_ x -> [draftsRemainingText lang (responseRemainingDrafts x) | not (null (responseRemainingDrafts x))]
                )
    ReassessComplianceOp r ->
        Pure $
            Write
                (with reassessCompliance r)
                ComplianceReassessed
                (map fst . responseReassessed)
                (\_ x -> [T.unwords [i, complianceText lang result] | (i, result) <- responseReassessed x])
    ClassifyEvidenceOp r ->
        Pure $ Write (with classifyEvidence r) EvidenceClassified (pure . responseClassified) none
    EstablishObligationOp r ->
        Pure $
            Write
                (with establishObligation r)
                ObligationEstablished
                (pure . responseObligation)
                (\state x -> retentionOfObligation state (responseRetention x))
    RecalculateRetentionOp r ->
        Pure $
            Write
                (with recalculateRetention r)
                RetentionRecalculated
                (pure . responseRecalculated)
                (\state x -> retentionOfObligation state (responseNewRetention x))
    ReleaseObligationOp r ->
        Pure $ Write (with releaseObligation r) ObligationReleased (pure . responseReleased) none
    RecordPreservationOp r ->
        Pure $ Write (with recordPreservation r) PreservationMeasured (pure . responsePreserved) none
    DeclarePracticeOp r ->
        Pure $ Write (with declarePractice r) PracticeDeclared (pure . responseDeclaredPeriod) none
    RelinkObservationOp r ->
        Pure $
            Write (with relinkObservation r) ObservationRelinked (pure . responseRelinkedObservation) none
    where
        with handler request env state = handler env state request
        none _ _ = []
        retentionOfObligation state = presentRetention lang state . map (uncurry RetentionRow) . toList
