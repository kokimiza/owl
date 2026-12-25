{- | 記録の操作のコマンドの構文（設計書 11.2）：締め・期間・固定資産・報告・消込・照合。

引数をリクエスト DTO に詰めるだけで、識別子の解決と業務規則はユースケースが行う。
構文に合わなければ 'Nothing'（呼び出し側が使い方を示す）。
-}
module Interface.Cli.Operation
    ( Operation (..)
    , closeOperation
    , periodOperation
    , assetOperation
    , reportOperation
    , taxOperation
    , recurringOperation
    , reversalOperation
    , clearOperation
    , reconcileOperation
    , taxpayerOperation
    , eventOperation
    , matchOperation
    , evidenceOperation
    , evidenceOperations
    , journalOperation
    , openingOperation
    , postOperation
    , reverseOperation
    , decideOperation
    , assessOperation
    , addOperation
    , importOperation
    , factEditOperation
    , decisionOperation
    , assessmentOperation
    , policyOperation
    , amendReportOperation
    , documentFieldsOperation
    , bookSettingOperation
    , transactionOption
    , accountOperation
    , masterOperation
    , amendOperation
    , complianceOperation
    )
where

import Control.Applicative ((<|>))
import Control.Monad (guard)
import Data.Functor ((<&>))
import Data.Maybe (fromMaybe, isJust, isNothing)
import Data.Text (Text)
import Data.Time.Calendar (Day)
import Text.Read (readMaybe)

import Data.List.NonEmpty qualified as NE
import Data.Text qualified as T

import Application.Port.Assessment.ConfirmAssessment (ConfirmAssessmentRequest (..))
import Application.Port.Assessment.ProposeAssessment (ProposeAssessmentRequest (..))
import Application.Port.Assessment.SupersedeAssessment (SupersedeAssessmentRequest (..))
import Application.Port.Assessment.WithdrawAssessment (WithdrawAssessmentRequest (..))
import Application.Port.Asset.DisposeAsset (DisposeAssetRequest (..))
import Application.Port.Asset.EstablishValuation (EstablishValuationRequest (..))
import Application.Port.Asset.MarkAvailable (MarkAvailableRequest (..))
import Application.Port.Asset.RegisterResource (RegisterResourceRequest (..))
import Application.Port.Asset.ReviseEstimate (ReviseEstimateRequest (..))
import Application.Port.Asset.RunDepreciation (RunDepreciationRequest (..))
import Application.Port.Book.ChangeBookSetting
    ( BookSettingRequest (..)
    , ChangeBookSettingRequest (..)
    )
import Application.Port.Chart.AddAccount (AddAccountRequest (..))
import Application.Port.Chart.AddSubaccount (AddSubaccountRequest (..))
import Application.Port.Chart.ChangeSubaccount (ChangeSubaccountRequest (..))
import Application.Port.Chart.DeactivateAccount (DeactivateAccountRequest (..))
import Application.Port.Chart.DeactivateSubaccount (DeactivateSubaccountRequest (..))
import Application.Port.Chart.MoveAccount (MoveAccountRequest (..))
import Application.Port.Chart.ReactivateAccount (ReactivateAccountRequest (..))
import Application.Port.Chart.ReactivateSubaccount (ReactivateSubaccountRequest (..))
import Application.Port.Chart.RenameAccount (RenameAccountRequest (..))
import Application.Port.Chart.SetSubaccountRequirement (SetSubaccountRequirementRequest (..))
import Application.Port.Clearing.CancelClearing (CancelClearingRequest (..))
import Application.Port.Clearing.CorrectClearing (CorrectClearingRequest (..))
import Application.Port.Clearing.RecordClearing (AllocationRequest (..), ClearingRequest (..))
import Application.Port.Closing.ClosePeriod (ClosePeriodRequest (..))
import Application.Port.Closing.CloseYear (CloseYearRequest (..))
import Application.Port.Closing.ReopenClose (ReopenCloseRequest (..))
import Application.Port.Compliance.ClassifyEvidence (ClassifyEvidenceRequest (..))
import Application.Port.Compliance.DeclarePractice (DeclarePracticeRequest (..))
import Application.Port.Compliance.EstablishObligation (EstablishObligationRequest (..))
import Application.Port.Compliance.ReassessCompliance (ReassessComplianceRequest (..))
import Application.Port.Compliance.RecalculateRetention (RecalculateRetentionRequest (..))
import Application.Port.Compliance.RecordPreservation
    ( RecordPreservationRequest (..)
    , TamperRequest (..)
    )
import Application.Port.Compliance.ReleaseObligation (ReleaseObligationRequest (..))
import Application.Port.Decision.ConfirmDecision (ConfirmDecisionRequest (..))
import Application.Port.Decision.ProposeDecision (ProposeDecisionRequest (..))
import Application.Port.Decision.RecordDecision (RecordDecisionRequest (..))
import Application.Port.Decision.SupersedeDecision (SupersedeDecisionRequest (..))
import Application.Port.Decision.WithdrawProposal (WithdrawProposalRequest (..))
import Application.Port.Evidence.ChangeEvidenceCounterparty (ChangeEvidenceCounterpartyRequest (..))
import Application.Port.Evidence.ConfirmDocumentFields (ConfirmDocumentFieldsRequest (..))
import Application.Port.Evidence.LinkEvidence (LinkEvidenceRequest (..))
import Application.Port.Evidence.RevokeWaiver (RevokeWaiverRequest (..))
import Application.Port.Evidence.SupersedeEvidence (SupersedeEvidenceRequest (..))
import Application.Port.Evidence.UnlinkEvidence (UnlinkEvidenceRequest (..))
import Application.Port.Evidence.WaiveEvidence (WaiveEvidenceRequest (..), WaiverInput (..))
import Application.Port.Evidence.WithdrawEvidence (WithdrawEvidenceRequest (..))
import Application.Port.Fact.ConfirmFact (ConfirmFactRequest (..))
import Application.Port.Fact.DiscardDraftFact (DiscardDraftFactRequest (..))
import Application.Port.Fact.EditDraftFact (EditDraftFactRequest (..))
import Application.Port.Fact.LinkFacts (LinkFactsRequest (..))
import Application.Port.Fact.RetractFact (RetractFactRequest (..))
import Application.Port.Fact.ReviseFact (ReviseFactRequest (..))
import Application.Port.Fact.RevokeFactLink (RevokeFactLinkRequest (..))
import Application.Port.Ingestion.DefineImportProfile (DefineImportProfileRequest (..))
import Application.Port.Ingestion.IdentifyObservation (IdentifyObservationRequest (..))
import Application.Port.Ingestion.IgnoreObservation (IgnoreObservationRequest (..))
import Application.Port.Ingestion.MarkDuplicate (MarkDuplicateRequest (..))
import Application.Port.Ingestion.RejectCandidate (RejectCandidateRequest (..))
import Application.Port.Ingestion.RelinkObservation (RelinkObservationRequest (..))
import Application.Port.Ingestion.UnresolveObservation (UnresolveObservationRequest (..))
import Application.Port.Journal.AddJournalLine (AddJournalLineRequest (..))
import Application.Port.Journal.CreateDraftJournal (CreateDraftJournalRequest (..))
import Application.Port.Journal.DiscardDraftJournal (DiscardDraftJournalRequest (..))
import Application.Port.Journal.EditJournalHeader (EditJournalHeaderRequest (..))
import Application.Port.Journal.EditJournalLine (EditJournalLineRequest (..))
import Application.Port.Journal.PostJournal (PostJournalRequest (..))
import Application.Port.Journal.PostValidDrafts (PostValidDraftsRequest (..))
import Application.Port.Journal.RemoveJournalLine (RemoveJournalLineRequest (..))
import Application.Port.Journal.ReverseJournal (ReverseJournalRequest (..))
import Application.Port.Management.ChangeRecurringAmount (ChangeRecurringAmountRequest (..))
import Application.Port.Management.DraftDueOccurrences (DraftDueOccurrencesRequest (..))
import Application.Port.Management.DraftOccurrence (DraftOccurrenceRequest (..))
import Application.Port.Management.DraftReversal (DraftReversalRequest (..))
import Application.Port.Management.RegisterRecurring (RegisterRecurringRequest (..))
import Application.Port.Management.StopRecurring (StopRecurringRequest (..))
import Application.Port.Management.WithdrawReversal (WithdrawReversalRequest (..))
import Application.Port.Master.ApplyJournalTemplate (ApplyJournalTemplateRequest (..))
import Application.Port.Master.ChangeCounterparty (ChangeCounterpartyRequest (..))
import Application.Port.Master.ChangeJournalTemplate (ChangeJournalTemplateRequest (..))
import Application.Port.Master.ChangeOffice (ChangeOfficeRequest (..))
import Application.Port.Master.CloseOffice (CloseOfficeRequest (..))
import Application.Port.Master.DeactivateCounterparty (DeactivateCounterpartyRequest (..))
import Application.Port.Master.DeactivateJournalTemplate (DeactivateJournalTemplateRequest (..))
import Application.Port.Master.ReactivateCounterparty (ReactivateCounterpartyRequest (..))
import Application.Port.Master.ReactivateJournalTemplate (ReactivateJournalTemplateRequest (..))
import Application.Port.Master.RegisterCounterparty (RegisterCounterpartyRequest (..))
import Application.Port.Master.RegisterJournalTemplate (RegisterJournalTemplateRequest (..))
import Application.Port.Master.RegisterOffice (RegisterOfficeRequest (..))
import Application.Port.Master.SetPrimaryOffice (SetPrimaryOfficeRequest (..))
import Application.Port.Period.AddFiscalYear (AddFiscalYearRequest (..))
import Application.Port.Policy.AdoptPolicyVersion (AdoptPolicyVersionRequest (..))
import Application.Port.Reconciliation.ConfirmReconciliation (ConfirmReconciliationRequest (..))
import Application.Port.Reconciliation.JustifyDifference (JustifyDifferenceRequest (..))
import Application.Port.Reconciliation.PairItems (PairItemsRequest (..))
import Application.Port.Reconciliation.StartReconciliation
    ( StartReconciliationRequest (..)
    , StatementBalanceRequest (..)
    )
import Application.Port.Reconciliation.UnpairItems (UnpairItemsRequest (..))
import Application.Port.Reporting.AmendReport (AmendReportRequest (..), AmendmentRequest (..))
import Application.Port.Reporting.ApproveReport (ApproveReportRequest (..))
import Application.Port.Reporting.FinalizeReport
    ( FinalizeReportRequest (..)
    , ReportRangeRequest (..)
    )
import Application.Port.Reporting.IssueReport (IssueReportRequest (..))
import Application.Port.Resolve.Input
    ( AckRequest (..)
    , AmendsRequest (..)
    , AnswerRequest (..)
    , AssessmentContentRequest (..)
    , AssessmentRequest (..)
    , ChangeRequest (..)
    , CounterpartyRequest (..)
    , DecisionRequest (..)
    , EstimateRequest (..)
    , FactContentRequest (..)
    , JournalRequest (..)
    , JournalTemplateRequest (..)
    , LineRequest (..)
    , MeasureRequest (..)
    , OfficeRequest (..)
    , OutcomeRequest (..)
    , PeriodEffectRequest (..)
    , ProfileRequest (..)
    , ReverseOnRequest (..)
    , TemplateLineRequest (..)
    )
import Application.Port.Tax.AssessTax (AssessTaxRequest (..), TaxContentRequest (..))
import Application.Port.Tax.ReassessTax (ReassessTaxRequest (..))
import Application.Port.Taxpayer.CorrectPeriodProfile (CorrectPeriodProfileRequest (..))
import Application.Port.Taxpayer.RecordPeriodProfile (RecordPeriodProfileRequest (..))
import Application.Port.Taxpayer.RegisterTaxpayer (RegisterTaxpayerRequest (..))
import Application.Port.Taxpayer.SelectConsumptionTaxMethod (SelectConsumptionTaxMethodRequest (..))
import Domain.Assessment
    ( ErrorConclusion (..)
    , FactorKind (..)
    , Materiality (..)
    , QualitativeFactor (..)
    )
import Domain.Book (emptyCheckInputs)
import Domain.Book.Account (Side (..))
import Domain.Decision (DecisionKind (..))
import Domain.Evidence (WaiverKind (..))
import Domain.Fact
    ( FactDates (..)
    , FactRelationKind (..)
    , RevisionKind (..)
    )
import Domain.Ingestion
    ( AmountColumns (..)
    , AmountFormat (..)
    , Column (..)
    , DateFormat (..)
    , Encoding (..)
    , NegativeFormat (..)
    , ProfileInput (..)
    )
import Domain.Ledger.JournalEntry (EntryKind (..))
import Domain.LegalRule (ConsumptionTaxStatus (..), TaxpayerType (..))
import Domain.Management (DayOfMonth (..), Schedule (..))
import Domain.Master.Counterparty (CounterpartyRole (..))
import Domain.Policy (PolicyTransition (..), StandardRef (..), Treatment (..))
import Domain.Preservation
    ( DocumentCategory (..)
    , ObligationInput (..)
    , PreservationProfile (..)
    , SearchArrangement (..)
    , TamperMeasure (..)
    )
import Domain.Reconciliation (DifferenceKind (..))
import Domain.Reporting (Issuance (..), IssueChannel (..), ReportBasis (..), ReportKind (..))
import Domain.Shared.Money (RoundingMethod (..))
import Domain.Tax (TaxCategory (..))
import Domain.Taxpayer (ConsumptionTaxMethod (..), Filing (..))
import Interface.Catalog.Token
    ( entityKindTokens
    , factKindTokens
    , listSeparator
    , sideTokens
    , tokenOf
    , transactionFieldSeparator
    , transactionLineSeparator
    , treatmentTokens
    )
import Interface.Cli.Args
import Interface.Controller.Form (yesNo)
import Interface.Controller.Transaction.RecordTransaction (TransactionField (..))


-- | 記録の操作。識別子はまだ解決していない文字列。
data Operation
    = ClosePeriodOp ClosePeriodRequest
    | CloseYearOp CloseYearRequest
    | ReopenCloseOp ReopenCloseRequest
    | AddFiscalYearOp AddFiscalYearRequest
    | RegisterResourceOp RegisterResourceRequest
    | MarkAvailableOp MarkAvailableRequest
    | EstablishValuationOp EstablishValuationRequest
    | ReviseEstimateOp ReviseEstimateRequest
    | RunDepreciationOp RunDepreciationRequest
    | DisposeAssetOp DisposeAssetRequest
    | FinalizeReportOp FinalizeReportRequest
    | ApproveReportOp ApproveReportRequest
    | IssueReportOp IssueReportRequest
    | RecordClearingOp ClearingRequest
    | CancelClearingOp CancelClearingRequest
    | CorrectClearingOp CorrectClearingRequest
    | StartReconciliationOp StartReconciliationRequest
    | PairItemsOp PairItemsRequest
    | UnpairItemsOp UnpairItemsRequest
    | JustifyDifferenceOp JustifyDifferenceRequest
    | ConfirmReconciliationOp ConfirmReconciliationRequest
    | RegisterTaxpayerOp RegisterTaxpayerRequest
    | RecordPeriodProfileOp RecordPeriodProfileRequest
    | CorrectPeriodProfileOp CorrectPeriodProfileRequest
    | SelectConsumptionTaxMethodOp SelectConsumptionTaxMethodRequest
    | AssessTaxOp AssessTaxRequest
    | ReassessTaxOp ReassessTaxRequest
    | ConfirmFactOp ConfirmFactRequest
    | DiscardDraftFactOp DiscardDraftFactRequest
    | RetractFactOp RetractFactRequest
    | LinkFactsOp LinkFactsRequest
    | RevokeFactLinkOp RevokeFactLinkRequest
    | IdentifyObservationOp IdentifyObservationRequest
    | RejectCandidateOp RejectCandidateRequest
    | MarkDuplicateOp MarkDuplicateRequest
    | IgnoreObservationOp IgnoreObservationRequest
    | UnresolveObservationOp UnresolveObservationRequest
    | LinkEvidenceOp LinkEvidenceRequest
    | UnlinkEvidenceOp UnlinkEvidenceRequest
    | SupersedeEvidenceOp SupersedeEvidenceRequest
    | WithdrawEvidenceOp WithdrawEvidenceRequest
    | WaiveEvidenceOp WaiveEvidenceRequest
    | RevokeWaiverOp RevokeWaiverRequest
    | ChangeEvidenceCounterpartyOp ChangeEvidenceCounterpartyRequest
    | CreateDraftJournalOp CreateDraftJournalRequest
    | EditJournalHeaderOp EditJournalHeaderRequest
    | AddJournalLineOp AddJournalLineRequest
    | EditJournalLineOp EditJournalLineRequest
    | RemoveJournalLineOp RemoveJournalLineRequest
    | DiscardDraftJournalOp DiscardDraftJournalRequest
    | PostJournalOp PostJournalRequest
    | ReverseJournalOp ReverseJournalRequest
    | ConfirmDecisionOp ConfirmDecisionRequest
    | WithdrawProposalOp WithdrawProposalRequest
    | ConfirmAssessmentOp ConfirmAssessmentRequest
    | WithdrawAssessmentOp WithdrawAssessmentRequest
    | DefineImportProfileOp DefineImportProfileRequest
    | EditDraftFactOp EditDraftFactRequest
    | ReviseFactOp ReviseFactRequest
    | RecordDecisionOp RecordDecisionRequest
    | ProposeDecisionOp ProposeDecisionRequest
    | SupersedeDecisionOp SupersedeDecisionRequest
    | ProposeAssessmentOp ProposeAssessmentRequest
    | SupersedeAssessmentOp SupersedeAssessmentRequest
    | AdoptPolicyVersionOp AdoptPolicyVersionRequest
    | AmendReportOp AmendReportRequest
    | ConfirmDocumentFieldsOp ConfirmDocumentFieldsRequest
    | ChangeBookSettingOp ChangeBookSettingRequest
    | AddAccountOp AddAccountRequest
    | AddSubaccountOp AddSubaccountRequest
    | ChangeSubaccountOp ChangeSubaccountRequest
    | DeactivateAccountOp DeactivateAccountRequest
    | DeactivateSubaccountOp DeactivateSubaccountRequest
    | MoveAccountOp MoveAccountRequest
    | ReactivateAccountOp ReactivateAccountRequest
    | ReactivateSubaccountOp ReactivateSubaccountRequest
    | RenameAccountOp RenameAccountRequest
    | SetSubaccountRequirementOp SetSubaccountRequirementRequest
    | ApplyJournalTemplateOp ApplyJournalTemplateRequest
    | ChangeCounterpartyOp ChangeCounterpartyRequest
    | ChangeJournalTemplateOp ChangeJournalTemplateRequest
    | ChangeOfficeOp ChangeOfficeRequest
    | CloseOfficeOp CloseOfficeRequest
    | DeactivateCounterpartyOp DeactivateCounterpartyRequest
    | DeactivateJournalTemplateOp DeactivateJournalTemplateRequest
    | ReactivateCounterpartyOp ReactivateCounterpartyRequest
    | ReactivateJournalTemplateOp ReactivateJournalTemplateRequest
    | RegisterCounterpartyOp RegisterCounterpartyRequest
    | RegisterJournalTemplateOp RegisterJournalTemplateRequest
    | RegisterRecurringOp RegisterRecurringRequest
    | ChangeRecurringAmountOp ChangeRecurringAmountRequest
    | StopRecurringOp StopRecurringRequest
    | DraftOccurrenceOp DraftOccurrenceRequest
    | DraftDueOccurrencesOp DraftDueOccurrencesRequest
    | DraftReversalOp DraftReversalRequest
    | DraftDueReversalsOp
    | WithdrawReversalOp WithdrawReversalRequest
    | RegisterOfficeOp RegisterOfficeRequest
    | SetPrimaryOfficeOp SetPrimaryOfficeRequest
    | PostValidDraftsOp PostValidDraftsRequest
    | ReassessComplianceOp ReassessComplianceRequest
    | ClassifyEvidenceOp ClassifyEvidenceRequest
    | EstablishObligationOp EstablishObligationRequest
    | RecalculateRetentionOp RecalculateRetentionRequest
    | ReleaseObligationOp ReleaseObligationRequest
    | RecordPreservationOp RecordPreservationRequest
    | DeclarePracticeOp DeclarePracticeRequest
    | RelinkObservationOp RelinkObservationRequest
    | -- | 明細のファイルの取込（ファイル・取込プロファイル・口座の科目コード・網羅する期間）
      ImportStatementOp FilePath Text Text (Maybe (Day, Day))
    | -- | 取引の記録（画面の取引の入力欄と同じ値。欄の読み方と検証は画面と共有する）
      RecordTransactionOp [(TransactionField, Text)]
    deriving stock (Eq, Show)


{- | 法定保存の記録（@owl compliance classify|oblige|recalculate|release|measure|practice|reassess@）。
@reassess@ は証憑を省略すれば、適合と判定できていない電子取引データのすべてを評価し直す。
-}
complianceOperation :: [String] -> Maybe (FilePath, Operation)
complianceOperation args = do
    (book, a) <-
        parsed
            []
            ["--answer"]
            [ "--evidence"
            , "--as"
            , "--reason"
            , "--period"
            , "--category"
            , "--base-day"
            , "--deduction"
            , "--loss-year"
            , "--measure"
            , "--regulation"
            , "--obligation"
            , "--detail"
            , "--search"
            ]
            args
    let
        only names = guard (all (`elem` ("--book" : names)) (map fst (valued a)))
        choice :: String -> [(String, x)] -> Maybe x
        choice name table = lookup name (valued a) >>= (`lookup` table)
        answered name = case lookup name (valued a) of
            Nothing -> Just Nothing
            Just v -> Just <$> lookup v [("yes", True), ("no", False)]
        -- 表にない値は @other:説明@ だけを受ける
        described :: (Text -> x) -> String -> [(String, x)] -> Maybe x
        described other name table =
            choice name table <|> do
                t <- required name a >>= fmap T.strip . T.stripPrefix "other:"
                other t <$ guard (not (T.null t))
    fmap (book,) $ case positional a of
        ["reassess"] -> do
            only ["--evidence"]
            pure (ReassessComplianceOp (ReassessComplianceRequest (text "--evidence" a)))
        ["classify", evidence] -> do
            only ["--as", "--reason"]
            profile <-
                choice
                    "--as"
                    [ ("electronic", ElectronicTransactionPreservation)
                    , ("scanner", ScannerPreservation)
                    , ("book", ElectronicBookPreservation)
                    , ("document", TaxDocumentPreservation)
                    , ("reference", NonStatutoryReference)
                    ]
            ClassifyEvidenceOp . ClassifyEvidenceRequest (T.pack evidence) profile <$> required "--reason" a
        ["oblige", evidence] -> do
            only ["--period", "--category", "--base-day", "--deduction", "--loss-year"]
            period <- required "--period" a
            category <-
                choice
                    "--category"
                    [ ("statutory-books", StatutoryBooks)
                    , ("other-books", OtherBooks)
                    , ("financial-statements", FinancialStatements)
                    , ("cash-documents", CashTransactionDocuments)
                    , ("other-documents", OtherDocuments)
                    , ("related-party", RelatedPartySpecifiedMatters)
                    ]
            EstablishObligationOp . EstablishObligationRequest (T.pack evidence) period
                <$> ( ObligationInput category
                        <$> optionalDay "--base-day" a
                        <*> answered "--deduction"
                        <*> answered "--loss-year"
                    )
        ["recalculate", obligation] -> do
            only ["--reason"]
            RecalculateRetentionOp . RecalculateRetentionRequest (T.pack obligation) <$> required "--reason" a
        ["release", obligation] -> do
            only ["--reason"]
            ReleaseObligationOp . ReleaseObligationRequest (T.pack obligation) <$> required "--reason" a
        ["measure", evidence] -> do
            only ["--measure", "--regulation", "--obligation", "--detail"]
            measure <- case (lookup "--measure" (valued a), text "--regulation" a) of
                (Just "regulation", Just regulation) -> Just (ByRegulation regulation)
                (Just _, Nothing) ->
                    Applied
                        <$> described
                            OtherMeasure
                            "--measure"
                            [ ("timestamp-received", TimestampReceived)
                            , ("timestamp-applied", TimestampApplied)
                            , ("correction-history", CorrectionHistorySystem)
                            , ("specified-system", SpecifiedRecordSystem)
                            ]
                _ -> Nothing
            RecordPreservationOp . RecordPreservationRequest (T.pack evidence) (text "--obligation" a) measure
                <$> required "--detail" a
        ["practice", period] -> do
            only ["--search", "--answer"]
            arrangement <-
                described
                    OtherException
                    "--search"
                    [ ("function", SearchFunction)
                    , ("sales-threshold", SalesThresholdExemption)
                    , ("paper-output", OrganizedPaperOutput)
                    , ("grace", GraceMeasure)
                    ]
            DeclarePracticeOp . DeclarePracticeRequest (T.pack period) arrangement
                <$> traverse conditionAnswer (many "--answer" a)
        _ -> Nothing


-- | 規則の前提への回答（@前提=yes|no@）。
conditionAnswer :: Text -> Maybe (Text, Bool)
conditionAnswer t = case T.breakOn "=" t of
    (condition, value)
        | not (T.null condition) -> (condition,) <$> (`lookup` [("=yes", True), ("=no", False)]) value
    _ -> Nothing


-- | @CHK=理由@ の承認（11.2 の @owl close --ack@）。
acknowledgements :: Args -> Maybe [AckRequest]
acknowledgements a = traverse ack (many "--ack" a)
    where
        ack t = case T.breakOn "=" t of
            (check, reason)
                | not (T.null check)
                , Just r <- T.stripPrefix "=" reason ->
                    Just (AckRequest check r)
            _ -> Nothing


-- | @owl close <YYYY-MM> | --year <FY>@ @[--ack CHK=理由 …]@
closeOperation :: [String] -> Maybe (FilePath, Operation)
closeOperation args = do
    (book, a) <- parsed [] ["--ack"] ["--year"] args
    acks <- acknowledgements a
    case (positional a, text "--year" a) of
        ([period], Nothing) -> pure (book, ClosePeriodOp (ClosePeriodRequest (T.pack period) acks emptyCheckInputs))
        ([], Just year) -> pure (book, CloseYearOp (CloseYearRequest year acks emptyCheckInputs))
        _ -> Nothing


-- | @owl period add-year --from <日> --to <日>@ / @reopen <締め> --reason@
periodOperation :: [String] -> Maybe (FilePath, Operation)
periodOperation args = do
    (book, a) <- parsed [] [] ["--from", "--to", "--reason"] args
    fmap (book,) $ case positional a of
        ["add-year"] -> AddFiscalYearOp <$> (AddFiscalYearRequest <$> day "--from" a <*> day "--to" a)
        ["reopen", close] -> ReopenCloseOp . ReopenCloseRequest (T.pack close) <$> required "--reason" a
        _ -> Nothing


-- | @owl asset register|available|establish|revise|depreciate|dispose@（FR-AST-*）
assetOperation :: [String] -> Maybe (FilePath, Operation)
assetOperation args = do
    (book, a) <-
        parsed
            ["--draft"]
            ["--fact"]
            [ "--acquired"
            , "--available"
            , "--serial"
            , "--date"
            , "--reason"
            , "--recognition"
            , "--asset-account"
            , "--accumulated-account"
            , "--expense-account"
            , "--cost"
            , "--life-months"
            , "--residual"
            , "--from"
            , "--fact"
            , "--proceeds"
            , "--cash-account"
            , "--gain-account"
            , "--loss-account"
            ]
            args
    let
        estimate = EstimateRequest <$> number "--life-months" a <*> number "--residual" a
        post = not (flag "--draft" a)
    fmap (book,) $ case positional a of
        ["register", name] ->
            RegisterResourceOp
                <$> ( RegisterResourceRequest (T.pack name)
                        <$> day "--acquired" a
                        <*> optionalDay "--available" a
                        <*> pure (text "--serial" a)
                        <*> pure (many "--fact" a)
                    )
        ["available", resource] ->
            MarkAvailableOp
                <$> (MarkAvailableRequest (T.pack resource) <$> day "--date" a <*> required "--reason" a)
        ["establish", resource] ->
            EstablishValuationOp
                <$> ( EstablishValuationRequest (T.pack resource)
                        <$> required "--recognition" a
                        <*> required "--asset-account" a
                        <*> required "--accumulated-account" a
                        <*> required "--expense-account" a
                        <*> number "--cost" a
                        <*> estimate
                        <*> required "--reason" a
                    )
        ["revise", resource] ->
            ReviseEstimateOp
                <$> (ReviseEstimateRequest (T.pack resource) <$> day "--from" a <*> estimate <*> required "--reason" a)
        ["depreciate", period] ->
            RunDepreciationOp . (\on -> RunDepreciationRequest (T.pack period) on post) <$> day "--date" a
        ["dispose", resource] -> do
            fact <- case many "--fact" a of
                [f] -> Just f
                _ -> Nothing
            DisposeAssetOp
                <$> ( DisposeAssetRequest (T.pack resource) fact
                        <$> day "--date" a
                        <*> number "--proceeds" a
                        <*> required "--cash-account" a
                        <*> required "--gain-account" a
                        <*> required "--loss-account" a
                        <*> required "--reason" a
                        <*> pure post
                    )
        _ -> Nothing


-- | @owl report finalize tb|bs|pl (--as-of <日> | --from <日> --to <日>)@ / @approve@ / @issue@（FR-RPT-*）
reportOperation :: [String] -> Maybe (FilePath, Operation)
reportOperation args = do
    (book, a) <-
        parsed
            ["--include-drafts"]
            ["--note"]
            ["--as-of", "--from", "--to", "--title", "--date", "--channel", "--recipient", "--ref"]
            args
    fmap (book,) $ case positional a of
        ["finalize", kind] -> do
            k <- lookup kind [("tb", TrialBalance), ("bs", BalanceSheet), ("pl", IncomeStatement)]
            range <- case (day "--as-of" a, day "--from" a, day "--to" a) of
                (Just on, Nothing, Nothing) -> Just (AsOf on)
                (Nothing, Just from, Just to) -> Just (Between from to)
                _ -> Nothing
            let
                basis = if flag "--include-drafts" a then IncludingDrafts else PostedOnly
            pure
                (FinalizeReportOp (FinalizeReportRequest k range basis (text "--title" a) (many "--note" a) Nothing))
        ["approve", report] -> ApproveReportOp . ApproveReportRequest (T.pack report) <$> day "--date" a
        ["issue", report] -> do
            channel <-
                lookup "--channel" (valued a)
                    >>= (`lookup` [("publication", Publication), ("submission", Submission), ("delivery", Delivery)])
            issuance <-
                Issuance
                    <$> day "--date" a
                    <*> pure channel
                    <*> required "--recipient" a
                    <*> pure (text "--ref" a)
                    <*> pure (text "--note" a)
            pure (IssueReportOp (IssueReportRequest (T.pack report) issuance))
        _ -> Nothing


{- | @owl clear <科目> --date <日> --to <発生明細>:<解消明細>=<金額> …@ / @cancel <CLR> --reason@ /
@correct <CLR> <科目> --date --to … --reason@（FR-CLR-*）
-}
clearOperation :: [String] -> Maybe (FilePath, Operation)
clearOperation args = do
    (book, a) <- parsed [] ["--to"] ["--date", "--memo", "--reason"] args
    let
        content account = do
            allocations <- traverse allocation (many "--to" a)
            guard (not (null allocations))
            on <- day "--date" a
            pure (ClearingRequest (T.pack account) on allocations (text "--memo" a))
    fmap (book,) $ case positional a of
        ["cancel", clearing] -> CancelClearingOp . CancelClearingRequest (T.pack clearing) <$> required "--reason" a
        ["correct", clearing, account] ->
            CorrectClearingOp
                <$> (CorrectClearingRequest (T.pack clearing) <$> content account <*> required "--reason" a)
        [account] -> RecordClearingOp <$> content account
        _ -> Nothing
    where
        allocation t = do
            let
                (pair, amount) = T.breakOn "=" t
                (origination, resolution) = T.breakOn ":" pair
            value <- T.stripPrefix "=" amount >>= readMaybe . T.unpack
            r <- T.stripPrefix ":" resolution
            guard (not (T.null origination) && not (T.null r))
            pure (AllocationRequest origination r value)


-- | @owl reconcile start|pair|unpair|justify|confirm@（FR-REC-*）
reconcileOperation :: [String] -> Maybe (FilePath, Operation)
reconcileOperation args = do
    (book, a) <-
        parsed
            []
            ["--import"]
            [ "--from"
            , "--until"
            , "--balance"
            , "--balance-date"
            , "--balance-evidence"
            , "--replaces"
            , "--reason"
            , "--kind"
            ]
            args
    fmap (book,) $ case positional a of
        ["start", account] -> do
            coverage <- (,) <$> day "--from" a <*> day "--until" a
            balance <- case (lookup "--balance" (valued a), isJust (lookup "--balance-date" (valued a))) of
                (Nothing, False) | Nothing <- text "--balance-evidence" a -> Just Nothing
                _ ->
                    Just
                        <$> ( StatementBalanceRequest
                                <$> day "--balance-date" a
                                <*> number "--balance" a
                                <*> required "--balance-evidence" a
                            )
            pure
                ( StartReconciliationOp
                    ( StartReconciliationRequest
                        (T.pack account)
                        (many "--import" a)
                        coverage
                        balance
                        (text "--replaces" a)
                    )
                )
        ["pair", reconciliation, observation, line] ->
            Just
                ( PairItemsOp
                    (PairItemsRequest (T.pack reconciliation) (T.pack observation) (T.pack line) (text "--reason" a))
                )
        ["unpair", reconciliation, observation] ->
            UnpairItemsOp . UnpairItemsRequest (T.pack reconciliation) (T.pack observation)
                <$> required "--reason" a
        ["justify", reconciliation, item] -> do
            kind <-
                lookup "--kind" (valued a)
                    >>= (`lookup` [("timing", TimingDifference), ("external", ExternalError), ("other", OtherDifference)])
            JustifyDifferenceOp . JustifyDifferenceRequest (T.pack reconciliation) (T.pack item) kind
                <$> required "--reason" a
        ["confirm", reconciliation] -> Just (ConfirmReconciliationOp (ConfirmReconciliationRequest (T.pack reconciliation)))
        _ -> Nothing


{- | @owl taxpayer register --legal-name 名前 [--business-name 屋号]@ /
@profile add|correct <課税期間> …@ / @method select <課税期間> <方式> …@（FR-TXP-001〜003）
-}
taxpayerOperation :: [String] -> Maybe (FilePath, Operation)
taxpayerOperation args = do
    (book, a) <-
        parsed
            []
            ["--answer"]
            [ "--legal-name"
            , "--business-name"
            , "--from"
            , "--to"
            , "--type"
            , "--filing"
            , "--consumption-tax"
            , "--invoice"
            , "--invoice-on"
            , "--fiscal-year"
            , "--rules"
            , "--base-taxable-sales"
            , "--base-sales"
            , "--extension"
            , "--reason"
            , "--applied-on"
            , "--election"
            ]
            args
    let
        profile period = do
            kind <- choice "--type" [("individual", IndividualBusiness), ("corporation", Corporation)]
            filing <- choice "--filing" [("blue", BlueReturn), ("white", WhiteReturn)]
            tax <- choice "--consumption-tax" [("taxable", TaxableBusiness), ("exempt", ExemptBusiness)]
            invoice <- case (text "--invoice" a, day "--invoice-on" a) of
                (Nothing, Nothing) -> Just Nothing
                (Just registration, Just on) -> Just (Just (registration, on))
                _ -> Nothing
            ProfileRequest (T.pack period)
                <$> day "--from" a
                <*> day "--to" a
                <*> pure kind
                <*> pure filing
                <*> pure tax
                <*> pure invoice
                <*> required "--fiscal-year" a
                <*> required "--rules" a
                <*> optionalNumber "--base-taxable-sales"
                <*> optionalNumber "--base-sales"
                <*> maybe (Just 0) readMaybe (lookup "--extension" (valued a))
        choice :: String -> [(String, x)] -> Maybe x
        choice name table = lookup name (valued a) >>= (`lookup` table)
        optionalNumber name = traverse readMaybe (lookup name (valued a))
    fmap (book,) $ case positional a of
        ["register"] ->
            RegisterTaxpayerOp . (`RegisterTaxpayerRequest` text "--business-name" a)
                <$> required "--legal-name" a
        ["profile", "add", period] -> RecordPeriodProfileOp . RecordPeriodProfileRequest <$> profile period
        ["profile", "correct", period] ->
            CorrectPeriodProfileOp
                <$> (CorrectPeriodProfileRequest <$> profile period <*> required "--reason" a)
        ["method", "select", period, method] -> do
            m <-
                lookup
                    method
                    [ ("general", GeneralTaxation)
                    , ("simplified", SimplifiedTaxation)
                    , ("two-tenths", SpecialTwoTenths)
                    , ("three-tenths", SpecialThreeTenths)
                    ]
            answers <- traverse conditionAnswer (many "--answer" a)
            appliedOn <- optionalDay "--applied-on" a
            pure
                ( SelectConsumptionTaxMethodOp
                    (SelectConsumptionTaxMethodRequest (T.pack period) m answers appliedOn (text "--election" a))
                )
        _ -> Nothing


{- | @owl tax assess <対象> --period <課税期間> <内容>@ / @reassess <TAX> <内容> --reason@（FR-TAX-001〜004・014）。
内容は @--category --rule [--rate --amount --tax] [--evidence …] [--answer 前提=yes|no …]@。
-}
taxOperation :: [String] -> Maybe (FilePath, Operation)
taxOperation args = do
    (book, a) <-
        parsed
            []
            ["--evidence", "--answer"]
            ["--period", "--category", "--rule", "--rate", "--amount", "--tax", "--reason"]
            args
    category <-
        lookup "--category" (valued a)
            >>= ( `lookup`
                    [ ("taxable", Taxable)
                    , ("non-taxable", NonTaxable)
                    , ("not-subject", NotSubjectToTax)
                    , ("export-exempt", ExportExempt)
                    ]
                )
    rule <- required "--rule" a
    rate <- traverse percentage (lookup "--rate" (valued a))
    taxable <- traverse readMaybe (lookup "--amount" (valued a))
    tax <- traverse readMaybe (lookup "--tax" (valued a))
    answers <- traverse conditionAnswer (many "--answer" a)
    let
        content = TaxContentRequest category rule rate taxable tax (many "--evidence" a) answers
    fmap (book,) $ case positional a of
        ["assess", subject]
            | isNothing (text "--reason" a) ->
                (\period -> AssessTaxOp (AssessTaxRequest (T.pack subject) period content))
                    <$> required "--period" a
        ["reassess", previous]
            | isNothing (text "--period" a) ->
                ReassessTaxOp . ReassessTaxRequest (T.pack previous) content <$> required "--reason" a
        _ -> Nothing


-- | 理由だけを取る操作（@<動詞> <ID> --reason@）。
reasoned :: Args -> (Text -> Text -> Operation) -> String -> Maybe Operation
reasoned a make subject = make (T.pack subject) <$> required "--reason" a


-- | 記録の時点（@--known-on@）を取る訂正。
knownOn :: Args -> Maybe (Maybe Day)
knownOn = optionalDay "--known-on"


-- | @owl event confirm|discard|retract|link|unlink@（FR-EVT-*）
eventOperation :: [String] -> Maybe (FilePath, Operation)
eventOperation args = do
    (book, a) <- parsed [] [] ["--reason", "--known-on", "--kind", "--amount"] args
    fmap (book,) $ case positional a of
        ["confirm", fact] -> Just (ConfirmFactOp (ConfirmFactRequest (T.pack fact)))
        ["discard", fact] -> Just (DiscardDraftFactOp (DiscardDraftFactRequest (T.pack fact)))
        ["retract", fact] -> do
            on <- knownOn a
            RetractFactOp . RetractFactRequest on (T.pack fact) <$> required "--reason" a
        ["link", from, to] -> do
            kind <-
                lookup "--kind" (valued a)
                    >>= ( `lookup`
                            [ ("settles", Settles)
                            , ("returns", Returns)
                            , ("refunds", Refunds)
                            , ("related", RelatedTo)
                            , ("modifies", Modifies)
                            ]
                        )
            amount <- traverse readMaybe (lookup "--amount" (valued a))
            pure (LinkFactsOp (LinkFactsRequest (T.pack from) (T.pack to) kind amount))
        ["unlink", link] -> reasoned a (\i r -> RevokeFactLinkOp (RevokeFactLinkRequest i r)) link
        _ -> Nothing


-- | @owl match confirm OBS EVT | reject OBS EVT | duplicate OBS ORIGINAL | ignore OBS | unresolve OBS@（FR-MAT-*）
matchOperation :: [String] -> Maybe (FilePath, Operation)
matchOperation args = do
    (book, a) <- parsed [] [] ["--reason"] args
    reason <- required "--reason" a
    fmap (book,) $ case positional a of
        ["confirm", observation, fact] ->
            Just (IdentifyObservationOp (IdentifyObservationRequest (T.pack observation) (T.pack fact) reason))
        ["reject", observation, fact] -> Just (RejectCandidateOp (RejectCandidateRequest (T.pack observation) (T.pack fact) reason))
        ["duplicate", observation, original] ->
            Just (MarkDuplicateOp (MarkDuplicateRequest (T.pack observation) (T.pack original) reason))
        ["ignore", observation] -> Just (IgnoreObservationOp (IgnoreObservationRequest (T.pack observation) reason))
        ["unresolve", observation] -> Just (UnresolveObservationOp (UnresolveObservationRequest (T.pack observation) reason))
        _ -> Nothing


-- | 証憑の記録の操作の名前（原本の取込・検索・取得は別の構文）。
evidenceOperations :: [String]
evidenceOperations = ["link", "unlink", "supersede", "withdraw", "waive", "revoke-waiver", "counterparty"]


-- | @owl evidence link|unlink|supersede|withdraw|waive|revoke-waiver|counterparty@（FR-EVD-*）
evidenceOperation :: [String] -> Maybe (FilePath, Operation)
evidenceOperation args = do
    (book, a) <-
        parsed
            ["--not-required", "--unobtainable", "--not-yet", "--lost"]
            []
            ["--reason", "--note", "--counterparty", "--legal-exception"]
            args
    fmap (book,) $ case positional a of
        ["link", evidence, subject] -> Just (LinkEvidenceOp (LinkEvidenceRequest (T.pack subject) (T.pack evidence) (text "--note" a)))
        ["unlink", link] -> reasoned a (\i r -> UnlinkEvidenceOp (UnlinkEvidenceRequest i r)) link
        ["supersede", old, new] ->
            SupersedeEvidenceOp . SupersedeEvidenceRequest (T.pack old) (T.pack new) <$> required "--reason" a
        ["withdraw", evidence] -> reasoned a (\i r -> WithdrawEvidenceOp (WithdrawEvidenceRequest i r)) evidence
        ["waive", subject] -> do
            kind <- case ([k | (f, k) <- waivers, flag f a], text "--legal-exception" a) of
                ([k], Nothing) -> Just (Plain k)
                ([], Just rule) -> Just (ByLegalException rule)
                _ -> Nothing
            WaiveEvidenceOp . WaiveEvidenceRequest (T.pack subject) kind <$> required "--reason" a
        ["revoke-waiver", waiver] -> reasoned a (\i r -> RevokeWaiverOp (RevokeWaiverRequest i r)) waiver
        ["counterparty", evidence] ->
            ChangeEvidenceCounterpartyOp
                . ChangeEvidenceCounterpartyRequest (T.pack evidence) (text "--counterparty" a)
                <$> required "--reason" a
        _ -> Nothing
    where
        waivers =
            [ ("--not-required", NotRequired)
            , ("--unobtainable", Unobtainable)
            , ("--not-yet", NotYetObtained)
            , ("--lost", Lost)
            ]


{- | 仕訳の明細 @<科目>[:<補助科目>]:<dr|cr>:<金額>[:<取引先>[:<期日>]]@（設計書 11.2 の @--line@）。
貸借の位置で補助科目の有無を見分ける。
-}
lineOf :: Text -> Maybe LineRequest
lineOf t = case T.splitOn ":" t of
    account : rest -> case rest of
        side : amount : more | Just s <- sideOf side -> build account Nothing s amount more
        subaccount : side : amount : more | Just s <- sideOf side -> build account (Just subaccount) s amount more
        _ -> Nothing
    [] -> Nothing
    where
        build account subaccount side amount more = do
            value <- readMaybe (T.unpack amount)
            (counterparty, due) <- case more of
                [] -> Just (Nothing, Nothing)
                [cp] -> Just (Just cp, Nothing)
                [cp, d] -> (Just cp,) . Just <$> readMaybe (T.unpack d)
                _ -> Nothing
            guard (not (T.null account))
            pure (LineRequest account side value counterparty due Nothing Nothing subaccount)


{- | @owl journal new --date --desc --line … --reason | edit JE --date --desc | add-line JE --line |
edit-line JE/n --line | remove-line JE/n | discard JE@（FR-JNL-007）
-}
journalOperation :: [String] -> Maybe (FilePath, Operation)
journalOperation args = do
    (book, a) <- parsed [] ["--line"] ["--date", "--desc", "--reason", "--reverse-on"] args
    reverseOn <- traverse reverseOnOf (text "--reverse-on" a)
    guard (isNothing reverseOn || positional a == ["new"])
    lines' <- traverse lineOf (many "--line" a)
    let
        one = case lines' of
            [l] -> Just l
            _ -> Nothing
    fmap (book,) $ case positional a of
        ["new"] ->
            CreateDraftJournalOp
                <$> ( CreateDraftJournalRequest Regular
                        <$> day "--date" a
                        <*> required "--desc" a
                        <*> pure lines'
                        <*> required "--reason" a
                        <*> pure reverseOn
                    )
        ["edit", entry] ->
            EditJournalHeaderOp
                <$> (EditJournalHeaderRequest (T.pack entry) <$> day "--date" a <*> required "--desc" a)
        ["add-line", entry] -> AddJournalLineOp . AddJournalLineRequest (T.pack entry) <$> one
        ["edit-line", line] -> EditJournalLineOp . EditJournalLineRequest (T.pack line) <$> one
        ["remove-line", line] -> Just (RemoveJournalLineOp (RemoveJournalLineRequest (T.pack line)))
        ["discard", entry] -> Just (DiscardDraftJournalOp (DiscardDraftJournalRequest (T.pack entry)))
        _ -> Nothing


-- | @owl opening --date <日> --line … --reason@：開始残高の下書き仕訳（FR-BOOK-004）。確定は @owl post@。
openingOperation :: [String] -> Maybe (FilePath, Operation)
openingOperation args = do
    (book, a) <- parsed [] ["--line"] ["--date", "--desc", "--reason"] args
    guard (null (positional a))
    lines' <- traverse lineOf (many "--line" a)
    guard (not (null lines'))
    on <- day "--date" a
    reason <- required "--reason" a
    pure
        ( book
        , CreateDraftJournalOp
            (CreateDraftJournalRequest Opening on (fromMaybe reason (text "--desc" a)) lines' reason Nothing)
        )


-- | @owl post <JE> [--ack-duplicate <JE>]… | --all-valid [--period YYYY-MM]@（FR-JNL-*）
postOperation :: [String] -> Maybe (FilePath, Operation)
postOperation args = do
    (book, a) <- parsed ["--all-valid"] ["--ack-duplicate"] ["--period"] args
    fmap (book,) $ case (positional a, flag "--all-valid" a, many "--ack-duplicate" a) of
        ([entry], False, acknowledged) -> Just (PostJournalOp (PostJournalRequest (T.pack entry) acknowledged))
        ([], True, []) -> Just (PostValidDraftsOp (PostValidDraftsRequest (text "--period" a)))
        _ -> Nothing


-- | @owl reverse <JE> --date <日> --reason [--cascade]@（FR-COR-001, FR-COR-006）
reverseOperation :: [String] -> Maybe (FilePath, Operation)
reverseOperation args = do
    (book, a) <- parsed ["--cascade"] [] ["--date", "--reason"] args
    case positional a of
        [entry] ->
            (book,) . ReverseJournalOp
                <$> ( ReverseJournalRequest (T.pack entry)
                        <$> day "--date" a
                        <*> required "--reason" a
                        <*> pure (flag "--cascade" a)
                    )
        _ -> Nothing


-- | @owl decide confirm <DEC> [--desc 摘要 [--post]] | withdraw <DEC> --reason@（FR-DEC-007）
decideOperation :: [String] -> Maybe (FilePath, Operation)
decideOperation args = do
    (book, a) <- parsed ["--post"] [] ["--desc", "--reason", "--reverse-on"] args
    reverseOn <- traverse reverseOnOf (text "--reverse-on" a)
    guard (isNothing reverseOn || isJust (text "--desc" a))
    fmap (book,) $ case positional a of
        ["confirm", decision] ->
            Just
                ( ConfirmDecisionOp
                    ( ConfirmDecisionRequest
                        (T.pack decision)
                        ((\desc -> JournalRequest desc (flag "--post" a) reverseOn) <$> text "--desc" a)
                    )
                )
        ["withdraw", decision] -> reasoned a (\i r -> WithdrawProposalOp (WithdrawProposalRequest i r)) decision
        _ -> Nothing


-- | @owl assess confirm <ASM> | withdraw <ASM> --reason@（FR-CHG-002〜004）
assessOperation :: [String] -> Maybe (FilePath, Operation)
assessOperation args = do
    (book, a) <- parsed [] [] ["--reason"] args
    fmap (book,) $ case positional a of
        ["confirm", assessment] -> Just (ConfirmAssessmentOp (ConfirmAssessmentRequest (T.pack assessment)))
        ["withdraw", assessment] -> reasoned a (\i r -> WithdrawAssessmentOp (WithdrawAssessmentRequest i r)) assessment
        _ -> Nothing


-- | 取引の記録の入力欄に当たるオプション（欄の読めない値を示すときの名前にも使う）。
transactionOption :: TransactionField -> String
transactionOption = \case
    KindField -> "KIND"
    DateField -> "--date"
    DescriptionField -> "--desc"
    CounterpartyField -> "--counterparty"
    LinesField -> "--line"
    EvidenceField -> "--evidence"
    ClearingsField -> "--clear"
    TreatmentField -> "--treatment"
    ReasonField -> "--decision-reason"
    ManualReasonField -> "--reason"
    PostField -> "--draft"


{- | @owl add <種類> --date --desc --line … --treatment --reason [--counterparty] [--evidence]… [--clear]…
[--decision-reason] [--draft]@（FR-EVT-*、7.1）。明細は @owl journal@ と同じ書き方で、画面の明細表の列に並べ直す。
消込対象は画面の取引の入力欄と同じ書き方。
-}
addOperation :: [String] -> Maybe (FilePath, Operation)
addOperation args = do
    (book, a) <-
        parsed
            ["--draft"]
            ["--line", "--evidence", "--clear"]
            ["--date", "--desc", "--counterparty", "--treatment", "--reason", "--decision-reason"]
            args
    kind <- case positional a of
        [k] -> Just (T.pack k)
        _ -> Nothing
    lines' <- traverse (fmap transactionLine . lineOf) (many "--line" a)
    let
        single field = [(field, v) | Just v <- [text (transactionOption field) a]]
        joined field separator =
            [ (field, T.intercalate separator vs)
            | let
                vs = many (transactionOption field) a
            , not (null vs)
            ]
    pure
        ( book
        , RecordTransactionOp $
            (KindField, kind)
                : concatMap
                    single
                    [DateField, DescriptionField, CounterpartyField, TreatmentField, ReasonField, ManualReasonField]
                    <> [(LinesField, T.intercalate (T.singleton transactionLineSeparator) lines') | not (null lines')]
                    <> joined EvidenceField (T.singleton listSeparator)
                    <> joined ClearingsField (T.singleton transactionLineSeparator)
                    <> [(PostField, tokenOf yesNo (not (flag "--draft" a)))]
        )


-- | 明細を画面の明細表の列（貸借|科目|金額|補助科目|部門|税区分|税込税抜|税額|支払期日|取引先|摘要）に並べる。
transactionLine :: LineRequest -> Text
transactionLine l =
    T.intercalate
        (T.singleton transactionFieldSeparator)
        [ tokenOf sideTokens (lrSide l)
        , lrAccount l
        , T.show (lrAmount l)
        , fromMaybe mempty (lrSubaccount l)
        , mempty
        , mempty
        , mempty
        , mempty
        , maybe mempty T.show (lrDueDate l)
        , fromMaybe mempty (lrCounterparty l)
        , mempty
        ]


{- | @owl import <FILE> --profile <NAME[\@版]> --account <CODE> [--from D --to D]@（FR-IMP-001）と
@owl import profile <NAME> --date <COL> [--date-format ymd-slash|ymd-hyphen] (--amount <COL> | --in <COL> --out <COL>)
--description <COL>… [--counterparty|--reference|--balance <COL>] [--encoding utf-8|cp932] [--delimiter <C>]
[--header-rows <N>] [--plain-amounts] [--negative minus|triangle|parentheses]@（FR-IMP-002）。
列は見出しの名前、または 1 から数えた列の番号。
-}
importOperation :: [String] -> Maybe (FilePath, Operation)
importOperation = \case
    "profile" : rest -> do
        (book, a) <-
            parsed
                ["--plain-amounts"]
                ["--description"]
                [ "--date"
                , "--date-format"
                , "--amount"
                , "--in"
                , "--out"
                , "--counterparty"
                , "--reference"
                , "--balance"
                , "--encoding"
                , "--delimiter"
                , "--header-rows"
                , "--negative"
                ]
                rest
        let
            column name = columnOf <$> lookup name (valued a)
            choice :: String -> x -> [(String, x)] -> Maybe x
            choice name fallback table = maybe (Just fallback) (`lookup` table) (lookup name (valued a))
        name <- case positional a of
            [n] -> Just (T.pack n)
            _ -> Nothing
        date <- column "--date"
        dateFormat <- choice "--date-format" YmdSlash [("ymd-slash", YmdSlash), ("ymd-hyphen", YmdHyphen)]
        amount <- case (column "--amount", column "--in", column "--out") of
            (Just signed, Nothing, Nothing) -> Just (Signed signed)
            (Nothing, Just incoming, Just outgoing) -> Just (InOut incoming outgoing)
            _ -> Nothing
        encoding <- choice "--encoding" Utf8 [("utf-8", Utf8), ("cp932", Cp932)]
        delimiter <- case lookup "--delimiter" (valued a) of
            Nothing -> Just ','
            Just [c] -> Just c
            Just _ -> Nothing
        headerRows <- maybe (Just 1) readMaybe (lookup "--header-rows" (valued a))
        negative <-
            choice "--negative" Minus [("minus", Minus), ("triangle", Triangle), ("parentheses", Parentheses)]
        let
            descriptions = map (columnOf . T.unpack) (many "--description" a)
        guard (not (null descriptions))
        pure
            ( book
            , DefineImportProfileOp . DefineImportProfileRequest name $
                ProfileInput {
                    profileEncoding = encoding
                    , profileDelimiter = delimiter
                    , profileHeaderRows = headerRows
                    , profileDate = (date, dateFormat)
                    , profileAmount = amount
                    , profileAmountFormat = AmountFormat (not (flag "--plain-amounts" a)) negative
                    , profileDescription = descriptions
                    , profileCounterparty = column "--counterparty"
                    , profileReference = column "--reference"
                    , profileBalance = column "--balance"
                    }
            )
    args -> do
        (book, a) <- parsed [] [] ["--profile", "--account", "--from", "--to"] args
        file <- case positional a of
            [f] -> Just f
            _ -> Nothing
        coverage <- case (lookup "--from" (valued a), lookup "--to" (valued a)) of
            (Nothing, Nothing) -> Just Nothing
            (Just _, Just _) -> Just <$> ((,) <$> day "--from" a <*> day "--to" a)
            _ -> Nothing
        ImportStatementOp file <$> required "--profile" a <*> required "--account" a <*> pure coverage
            <&> (book,)
    where
        columnOf v = maybe (Named (T.pack v)) Numbered (readMaybe v)


{- | 経済的事実の内容のオプション（@owl event edit|revise@）：
@--kind 種類 --date D --desc T --amount N [--counterparty CP] [--contracted D] [--invoiced D] [--settled D]
[--available D] [--item T]… [--contract CON]@
-}
factContentOf :: Args -> Maybe FactContentRequest
factContentOf a = do
    kind <- text "--kind" a >>= (`lookup` factKindTokens)
    occurred <- day "--date" a
    dates <-
        FactDates occurred
            <$> optionalDay "--contracted" a
            <*> optionalDay "--invoiced" a
            <*> optionalDay "--settled" a
            <*> optionalDay "--available" a
    FactContentRequest kind dates
        <$> required "--desc" a
        <*> pure (text "--counterparty" a)
        <*> number "--amount" a
        <*> pure (many "--item" a)
        <*> pure (text "--contract" a)


factContentOptions :: [String]
factContentOptions =
    [ "--kind"
    , "--date"
    , "--desc"
    , "--counterparty"
    , "--amount"
    , "--contracted"
    , "--invoiced"
    , "--settled"
    , "--available"
    , "--contract"
    ]


{- | @owl event edit <EVT> <内容>@（下書きの事実の編集）と
@owl event revise <EVT> --correct|--add-info <内容> --reason R [--known-on D]@（確定した事実の改訂、FR-EVT-*）
-}
factEditOperation :: [String] -> Maybe (FilePath, Operation)
factEditOperation args = do
    (book, a) <-
        parsed ["--correct", "--add-info"] ["--item"] ("--reason" : "--known-on" : factContentOptions) args
    content <- factContentOf a
    fmap (book,) $ case positional a of
        ["edit", fact] -> Just (EditDraftFactOp (EditDraftFactRequest (T.pack fact) content))
        ["revise", fact] -> do
            kind <- case (flag "--correct" a, flag "--add-info" a) of
                (True, False) -> Just CorrectsRecord
                (False, True) -> Just AddsInformation
                _ -> Nothing
            on <- knownOn a
            ReviseFactOp . ReviseFactRequest on (T.pack fact) kind content <$> required "--reason" a
        _ -> Nothing


{- | @owl decide new <対象>… <判断>@ と @owl decide supersede <DEC> <対象>… <判断> --because R@（FR-DEC-*）。
判断：@--kind recognition|non-recognition|measurement|classification|estimate|settlement --treatment T
--date D (--line L… --desc 摘要 [--post] [--correct JE | --adjust JE] | --no-posting [--why T]) [--reason R]
[--change estimate|presentation|policy:NAME\@V|error:ASM,ASM] [--manual] [--propose]
[--basis 項目=値]… [--effect 年度:科目:増減]… [--impracticable 年度=理由]@。
@--desc@ と @--post@ は作る仕訳の摘要と、下書きにとどめず確定するか。@--propose@ は確定せず提案として記録し、
仕訳は @owl decide confirm@ で作る。@--basis@ は判断の基礎とした事実、@--effect@ は遡及処理の期間別影響額
（借方を正）、@--impracticable@ はこれより前は実務上算定できない年度とその理由（6.17.8）。
-}
decisionOperation :: [String] -> Maybe (FilePath, Operation)
decisionOperation args = do
    (book, a) <-
        parsed
            ["--no-posting", "--manual", "--propose", "--post"]
            ["--line", "--basis", "--effect"]
            [ "--kind"
            , "--treatment"
            , "--date"
            , "--correct"
            , "--adjust"
            , "--why"
            , "--reason"
            , "--change"
            , "--because"
            , "--impracticable"
            , "--desc"
            , "--reverse-on"
            ]
            args
    basis <- traverse assignment (many "--basis" a)
    effects <- traverse effectOf (many "--effect" a)
    impracticable <- traverse assignment (text "--impracticable" a)
    kind <-
        lookup "--kind" (valued a)
            >>= ( `lookup`
                    [ ("recognition", Recognition)
                    , ("non-recognition", NonRecognition)
                    , ("measurement", Measurement)
                    , ("classification", Classification)
                    , ("estimate", Estimate)
                    , ("settlement", Settlement)
                    ]
                )
    treatment <-
        (\t -> fromMaybe (OtherTreatment t) (lookup t treatmentTokens)) <$> required "--treatment" a
    effective <- day "--date" a
    lines' <- traverse lineOf (many "--line" a)
    outcome <- case (NE.nonEmpty lines', flag "--no-posting" a, text "--correct" a, text "--adjust" a) of
        (Just ls, False, Nothing, Nothing) -> Just (PostLines ls)
        (Just ls, False, Just entry, Nothing) -> Just (AmendLines (CorrectEntry entry) ls)
        (Just ls, False, Nothing, Just entry) -> Just (AmendLines (AdjustEntry entry) ls)
        (Nothing, True, Nothing, Nothing) -> Just (NoPostingBecause (text "--why" a))
        _ -> Nothing
    change <- traverse changeOf (text "--change" a)
    -- 確定する判断に明細があれば、作る仕訳の摘要が要る。提案では仕訳を作らない（確定のときに指定する）
    reverseOn <- traverse reverseOnOf (text "--reverse-on" a)
    let
        journal = (\desc -> JournalRequest desc (flag "--post" a) reverseOn) <$> text "--desc" a
    guard (isNothing reverseOn || isJust journal)
    guard (flag "--propose" a || isJust journal == isJust (NE.nonEmpty lines'))
    let
        decision subjects =
            DecisionRequest {
                drSubjects = subjects
                , drKind = kind
                , drTreatment = treatment
                , drOutcome = outcome
                , drReason = text "--reason" a
                , drBasisFacts = basis
                , drEffectiveOn = effective
                , drManual = flag "--manual" a
                , drChange = change
                , drPeriodEffects = effects
                , drImpracticable = impracticable
                }
    fmap (book,) $ case positional a of
        "new" : subjects
            | Just ss <- NE.nonEmpty (map T.pack subjects)
            , isNothing (text "--because" a) ->
                Just $
                    if flag "--propose" a
                        then ProposeDecisionOp (ProposeDecisionRequest (decision ss))
                        else RecordDecisionOp (RecordDecisionRequest (decision ss) journal)
        "supersede" : old : subjects
            | Just ss <- NE.nonEmpty (map T.pack subjects)
            , not (flag "--propose" a) ->
                ( \because -> SupersedeDecisionOp (SupersedeDecisionRequest (T.pack old) (decision ss) because journal)
                )
                    <$> required "--because" a
        _ -> Nothing
    where
        effectOf t = case T.splitOn ":" t of
            [year, account, amount] -> PeriodEffectRequest year account <$> readMaybe (T.unpack amount)
            _ -> Nothing
        changeOf t = case T.breakOn ":" t of
            ("estimate", "") -> Just ChangeEstimate
            ("presentation", "") -> Just ChangePresentation
            ("none", "") -> Just ChangeNone
            ("policy", rest) -> uncurry ChangePolicy <$> policyVersionOf (T.drop 1 rest)
            ("error", rest) -> ChangeErrorCorrection <$> NE.nonEmpty (filter (not . T.null) (T.splitOn "," (T.drop 1 rest)))
            _ -> Nothing


-- | 方針の版 @NAME\@V@。
policyVersionOf :: Text -> Maybe (Text, Integer)
policyVersionOf t = case T.breakOnEnd "@" t of
    (prefix, version)
        | Just name <- T.stripSuffix "@" prefix
        , not (T.null name) ->
            (name,) <$> readMaybe (T.unpack version)
    _ -> Nothing


{- | @owl assess error <対象>… --existed A --obtainable A --reasonable A --conclusion prior|current|not-error [--known-on D]@ と
@owl assess materiality <ASM>… [--other ASM]… [--measure 名前:誤謬:基準名:基準額]… [--factor 要素:yes|no:説明]…
--conclusion material|not-material@（FR-CHG-002〜004）。共通：@--reason R [--standard ias8]…@。
回答 A は @yes|no|undetermined:理由@。@owl assess supersede <ASM> error|materiality …  --because R@ は改める。
-}
assessmentOperation :: [String] -> Maybe (FilePath, Operation)
assessmentOperation args = do
    (book, a) <-
        parsed
            []
            ["--other", "--measure", "--factor", "--standard"]
            ["--existed", "--obtainable", "--reasonable", "--conclusion", "--known-on", "--reason", "--because"]
            args
    standards <- traverse standardOf (many "--standard" a)
    reason <- required "--reason" a
    let
        assessment content = AssessmentRequest content reason standards
        answer name = do
            (word, rest) <- T.breakOn ":" <$> text name a
            because <- T.stripPrefix ":" rest
            make <- lookup word [("yes", YesBecause), ("no", NoBecause), ("undetermined", UndeterminedBecause)]
            make because <$ guard (not (T.null (T.strip because)))
        contentOf = \case
            "error" : subjects -> do
                ss <- NE.nonEmpty (map T.pack subjects)
                on <- knownOn a
                conclusion <-
                    lookup "--conclusion" (valued a)
                        >>= (`lookup` [("prior", PriorPeriodError), ("current", CurrentPeriodError), ("not-error", NotAnError)])
                ErrorRequest ss on
                    <$> answer "--existed"
                    <*> answer "--obtainable"
                    <*> answer "--reasonable"
                    <*> pure conclusion
            "materiality" : targets -> do
                ts <- NE.nonEmpty (map T.pack targets)
                measures <- traverse measureOf (many "--measure" a)
                factors <- traverse factorOf (many "--factor" a)
                conclusion <-
                    lookup "--conclusion" (valued a)
                        >>= (`lookup` [("material", Material), ("not-material", NotMaterial)])
                pure (MaterialityRequest ts (many "--other" a) measures factors conclusion)
            _ -> Nothing
    fmap (book,) $ case positional a of
        "supersede" : old : rest ->
            ( \content because -> SupersedeAssessmentOp (SupersedeAssessmentRequest (T.pack old) (assessment content) because)
            )
                <$> contentOf rest
                <*> required "--because" a
        rest
            | isNothing (text "--because" a) ->
                ProposeAssessmentOp . ProposeAssessmentRequest . assessment <$> contentOf rest
        _ -> Nothing
    where
        standardOf t =
            lookup
                t
                [ ("conceptual-framework", ConceptualFramework)
                , ("ias1", IAS1)
                , ("ias8", IAS8)
                , ("ias16", IAS16)
                , ("ifrs15", IFRS15)
                ]
        measureOf t = case T.splitOn ":" t of
            [name, misstatement, benchmarkName, benchmark] ->
                MeasureRequest name
                    <$> readMaybe (T.unpack misstatement)
                    <*> pure benchmarkName
                    <*> readMaybe (T.unpack benchmark)
            _ -> Nothing
        factorOf t = case T.splitOn ":" t of
            kind : present : note ->
                QualitativeFactor (factorKind kind)
                    <$> lookup present [("yes", True), ("no", False)]
                    <*> pure (T.intercalate ":" note)
            _ -> Nothing
        factorKind k =
            fromMaybe (OtherFactor k) $
                lookup
                    k
                    [ ("turns-profit-into-loss", TurnsProfitIntoLoss)
                    , ("changes-trend", ChangesTrend)
                    , ("fraud", Fraud)
                    , ("legal-violation", LegalViolation)
                    , ("related-party", RelatedParty)
                    , ("earnings-management", EarningsManagement)
                    , ("affects-users-decisions", AffectsUsersDecisions)
                    ]


-- | @owl policy adopt --from D [--retrospective] [--rounding down|up|half-up|half-even] [--threshold JPY] --reason R@（FR-POL-*）
policyOperation :: [String] -> Maybe (FilePath, Operation)
policyOperation args = do
    (book, a) <- parsed ["--retrospective"] [] ["--from", "--rounding", "--threshold", "--reason"] args
    guard (positional a == ["adopt"])
    rounding <-
        traverse
            (`lookup` [("down", Down), ("up", Up), ("half-up", HalfUp), ("half-even", HalfEven)])
            (lookup "--rounding" (valued a))
    threshold <- traverse readMaybe (lookup "--threshold" (valued a))
    request <-
        AdoptPolicyVersionRequest (if flag "--retrospective" a then Retrospective else Prospective)
            <$> day "--from" a
            <*> pure rounding
            <*> pure threshold
            <*> required "--reason" a
    pure (book, AdoptPolicyVersionOp request)


{- | @owl report restate <RPT> --decision DEC… | retro <RPT> --policy NAME\@V --decision DEC… | reclassify <RPT> --reason R@
@[--title T] [--note N]…@（交付済みの報告の修正、FR-RPT-*）
-}
amendReportOperation :: [String] -> Maybe (FilePath, Operation)
amendReportOperation args = do
    (book, a) <- parsed [] ["--decision", "--note"] ["--policy", "--reason", "--title"] args
    let
        decisions = NE.nonEmpty (many "--decision" a)
    (report, amendment) <- case positional a of
        ["restate", report] -> (report,) . RestateWith <$> decisions
        ["retro", report] -> do
            (name, version) <- text "--policy" a >>= policyVersionOf
            (report,) . ApplyRetrospectively name version <$> decisions
        ["reclassify", report] -> (report,) . ReclassifyBecause <$> required "--reason" a
        _ -> Nothing
    pure
        ( book
        , AmendReportOp (AmendReportRequest (T.pack report) amendment (text "--title" a) (many "--note" a))
        )


{- | @owl evidence confirm-fields <EVD> [--date D] [--issued D] [--amount N] [--counterparty T] [--issuer T]
[--recipient T] [--registration T] [--content T] [--tax 税率%:対価:税額]…@（証憑の記載事項の確認、FR-EVD-*）
-}
documentFieldsOperation :: [String] -> Maybe (FilePath, Operation)
documentFieldsOperation args = do
    (book, a) <-
        parsed
            []
            ["--tax"]
            [ "--date"
            , "--issued"
            , "--amount"
            , "--counterparty"
            , "--issuer"
            , "--recipient"
            , "--registration"
            , "--content"
            ]
            args
    evidence <- case positional a of
        ["confirm-fields", e] -> Just (T.pack e)
        _ -> Nothing
    breakdown <- traverse taxOf (many "--tax" a)
    request <-
        ConfirmDocumentFieldsRequest evidence
            <$> optionalDay "--date" a
            <*> optionalDay "--issued" a
            <*> traverse readMaybe (lookup "--amount" (valued a))
            <*> pure (text "--counterparty" a)
            <*> pure (text "--issuer" a)
            <*> pure (text "--recipient" a)
            <*> pure (text "--registration" a)
            <*> pure (text "--content" a)
            <*> pure (breakdown <$ guard (not (null breakdown)))
    pure (book, ConfirmDocumentFieldsOp request)
    where
        taxOf t = case T.splitOn ":" t of
            [rate, base, tax] ->
                (,,)
                    <$> ((/ 100) . toRational <$> (readMaybe (T.unpack rate) :: Maybe Integer))
                    <*> readMaybe (T.unpack base)
                    <*> readMaybe (T.unpack tax)
            _ -> Nothing


-- | @owl book rename NAME | entity NAME --kind 個人事業主|法人|個人 | currency CODE | time-zone ZONE --reason R@（B3）
bookSettingOperation :: [String] -> Maybe (FilePath, Operation)
bookSettingOperation args = do
    (book, a) <- parsed [] [] ["--kind", "--reason"] args
    setting <- case positional a of
        ["rename", name] -> Just (RenameBookTo (T.pack name))
        ["entity", name] -> ChangeEntityTo (T.pack name) <$> (text "--kind" a >>= (`lookup` entityKindTokens))
        ["currency", code'] -> Just (ChangeCurrencyTo (T.pack code'))
        ["time-zone", zone] -> Just (ChangeTimeZoneTo (T.pack zone))
        _ -> Nothing
    (book,) . ChangeBookSettingOp . ChangeBookSettingRequest setting <$> required "--reason" a


-- | @名前=値@。どちらも空にできない。
assignment :: Text -> Maybe (Text, Text)
assignment t = case T.breakOn "=" t of
    (name, value)
        | not (T.null (T.strip name))
        , Just v <- T.stripPrefix "=" value
        , not (T.null (T.strip v)) ->
            Just (name, v)
    _ -> Nothing


{- | @owl account add CODE NAME --parent CODE [--summary] [--contra] [--open-item] [--reconcilable]@ と、
@rename CODE NEW-CODE NEW-NAME | move CODE PARENT | deactivate CODE | reactivate CODE@、
@subaccount add ACC SUB NAME | change ACC SUB NEW-SUB NEW-NAME | deactivate ACC SUB | reactivate ACC SUB@、
@subaccount-requirement ACC required|optional@。追加のほかは @--reason@ を要する（FR-ACC-*、FR-MST-003）。
-}
accountOperation :: [String] -> Maybe (FilePath, Operation)
accountOperation args = do
    (book, a) <-
        parsed ["--summary", "--contra", "--open-item", "--reconcilable"] [] ["--parent", "--reason"] args
    let
        because make = make <$> required "--reason" a
    fmap (book,) $ case map T.pack (positional a) of
        ["add", code', name] ->
            ( \parent ->
                AddAccountOp $
                    AddAccountRequest {
                        aaCode = code'
                        , aaName = name
                        , aaParent = parent
                        , aaPostable = not (flag "--summary" a)
                        , aaContra = flag "--contra" a
                        , aaOpenItem = flag "--open-item" a
                        , aaReconcilable = flag "--reconcilable" a
                        }
            )
                <$> required "--parent" a
        ["rename", code', new, name] -> because (RenameAccountOp . RenameAccountRequest code' new name)
        ["move", code', parent] -> because (MoveAccountOp . MoveAccountRequest code' parent)
        ["deactivate", code'] -> because (DeactivateAccountOp . DeactivateAccountRequest code')
        ["reactivate", code'] -> because (ReactivateAccountOp . ReactivateAccountRequest code')
        ["subaccount", "add", account, sub, name] -> Just (AddSubaccountOp (AddSubaccountRequest account sub name))
        ["subaccount", "change", account, sub, new, name] ->
            because (ChangeSubaccountOp . ChangeSubaccountRequest account sub new name)
        ["subaccount", "deactivate", account, sub] ->
            because (DeactivateSubaccountOp . DeactivateSubaccountRequest account sub)
        ["subaccount", "reactivate", account, sub] ->
            because (ReactivateSubaccountOp . ReactivateSubaccountRequest account sub)
        ["subaccount-requirement", account, "required"] ->
            because (SetSubaccountRequirementOp . SetSubaccountRequirementRequest account True)
        ["subaccount-requirement", account, "optional"] ->
            because (SetSubaccountRequirementOp . SetSubaccountRequirementRequest account False)
        _ -> Nothing


{- | @owl master office|counterparty|template@ の登録・変更・使用の停止と再開（FR-MST-001、004、005）。

* 拠点：@add|change OFF --name --address --opened-on [--postal]@、@set-primary OFF@、@close OFF --date [--successor OFF]@
* 取引先：@add|change CP --name [--kana] [--registration] [--terms] [--invoice-checked D] --role customer|supplier|other …@
* 仕訳辞書：@add|change TPL --name --desc [--term]… --line 科目[:補助]:dr|cr[:金額[:取引先]]…@、
  @apply TPL --date [--desc] [--amount 明細番号=金額]…@（下書きだけを作る。MS8）

@change@ は内容の全部を指定する。@add@ のほかは @--reason@ を要する。
-}
masterOperation :: [String] -> Maybe (FilePath, Operation)
masterOperation = \case
    "office" : args -> do
        (book, a) <-
            parsed
                []
                []
                ["--name", "--address", "--postal", "--opened-on", "--reason", "--date", "--successor"]
                args
        let
            because make = make <$> required "--reason" a
            office =
                OfficeRequest
                    <$> required "--name" a
                    <*> pure (text "--postal" a)
                    <*> required "--address" a
                    <*> day "--opened-on" a
        fmap (book,) $ case map T.pack (positional a) of
            ["add"] -> RegisterOfficeOp . RegisterOfficeRequest <$> office
            ["change", key] -> office >>= \o -> because (ChangeOfficeOp . ChangeOfficeRequest key o)
            ["set-primary", key] -> because (SetPrimaryOfficeOp . SetPrimaryOfficeRequest key)
            ["close", key] ->
                day "--date" a
                    >>= \on -> because (CloseOfficeOp . CloseOfficeRequest key on (text "--successor" a))
            _ -> Nothing
    "counterparty" : args -> do
        (book, a) <-
            parsed
                []
                ["--role"]
                ["--name", "--kana", "--registration", "--terms", "--invoice-checked", "--reason"]
                args
        let
            because make = make <$> required "--reason" a
            role = (`lookup` [("customer", Customer), ("supplier", Supplier), ("other", Other)])
            party =
                CounterpartyRequest
                    <$> required "--name" a
                    <*> pure (text "--kana" a)
                    <*> pure (text "--registration" a)
                    <*> pure (text "--terms" a)
                    <*> optionalDay "--invoice-checked" a
                    <*> (traverse role (many "--role" a) >>= NE.nonEmpty)
        fmap (book,) $ case map T.pack (positional a) of
            ["add"] -> RegisterCounterpartyOp . RegisterCounterpartyRequest <$> party
            ["change", key] -> party >>= \p -> because (ChangeCounterpartyOp . ChangeCounterpartyRequest key p)
            ["deactivate", key] -> because (DeactivateCounterpartyOp . DeactivateCounterpartyRequest key)
            ["reactivate", key] -> because (ReactivateCounterpartyOp . ReactivateCounterpartyRequest key)
            _ -> Nothing
    "template" : args -> do
        (book, a) <-
            parsed [] ["--term", "--line", "--amount"] ["--name", "--desc", "--date", "--reason"] args
        let
            because make = make <$> required "--reason" a
            template =
                JournalTemplateRequest
                    <$> required "--name" a
                    <*> pure (many "--term" a)
                    <*> required "--desc" a
                    <*> (traverse templateLineOf (many "--line" a) >>= NE.nonEmpty)
        fmap (book,) $ case map T.pack (positional a) of
            ["add"] -> RegisterJournalTemplateOp . RegisterJournalTemplateRequest <$> template
            ["change", key] ->
                template >>= \t -> because (ChangeJournalTemplateOp . ChangeJournalTemplateRequest key t)
            ["deactivate", key] -> because (DeactivateJournalTemplateOp . DeactivateJournalTemplateRequest key)
            ["reactivate", key] -> because (ReactivateJournalTemplateOp . ReactivateJournalTemplateRequest key)
            ["apply", key] -> do
                on <- day "--date" a
                amounts <- traverse lineAmountOf (many "--amount" a)
                because (ApplyJournalTemplateOp . ApplyJournalTemplateRequest key on (text "--desc" a) amounts)
            _ -> Nothing
    _ -> Nothing


-- | 明細の番号ごとの金額（@番号=金額@）。
lineAmountOf :: Text -> Maybe (Int, Integer)
lineAmountOf t = do
    (line, amount) <- assignment t
    (,) <$> readMaybe (T.unpack line) <*> readMaybe (T.unpack amount)


-- | @owl recurring add|change-amount|stop|draft …@（FR-MGT-003）。下書きまでを作り、確定は @owl post@ で行う。
recurringOperation :: [String] -> Maybe (FilePath, Operation)
recurringOperation = \case
    "add" : args -> do
        (book, a) <-
            parsed
                []
                ["--line", "--amount"]
                ["--desc", "--every", "--day", "--month", "--from", "--to", "--template"]
                args
        [] <- Just (positional a)
        on <-
            lookup "--day" (valued a) >>= \case
                "month-end" -> Just EndOfMonth
                word -> MonthDay <$> readMaybe word
        schedule <- case (lookup "--every" (valued a), lookup "--month" (valued a)) of
            (Just "month", Nothing) -> Just (Monthly on)
            (Just "year", Just month) -> (`Yearly` on) <$> readMaybe month
            _ -> Nothing
        source <- case (text "--template" a, many "--line" a) of
            (Just template, []) -> Just (Left template)
            (Nothing, given) -> Right <$> (traverse templateLineOf given >>= NE.nonEmpty)
            _ -> Nothing
        request <-
            RegisterRecurringRequest
                <$> required "--desc" a
                <*> pure source
                <*> pure schedule
                <*> traverse lineAmountOf (many "--amount" a)
                <*> day "--from" a
                <*> optionalDay "--to" a
        pure (book, RegisterRecurringOp request)
    "change-amount" : args -> do
        (book, a) <- parsed [] ["--amount"] ["--from", "--reason"] args
        [recurring] <- Just (positional a)
        amounts@(_ : _) <- traverse lineAmountOf (many "--amount" a)
        from <- day "--from" a
        (book,) . ChangeRecurringAmountOp . ChangeRecurringAmountRequest (T.pack recurring) from amounts
            <$> required "--reason" a
    "stop" : args -> do
        (book, a) <- parsed [] [] ["--from", "--reason"] args
        [recurring] <- Just (positional a)
        from <- day "--from" a
        (book,) . StopRecurringOp . StopRecurringRequest (T.pack recurring) from <$> required "--reason" a
    "draft" : args -> do
        (book, a) <- parsed ["--due"] ["--amount"] ["--on", "--through"] args
        amounts <- traverse lineAmountOf (many "--amount" a)
        case (flag "--due" a, positional a, lookup "--on" (valued a), lookup "--through" (valued a)) of
            (True, [], Nothing, _)
                | null amounts ->
                    (book,) . DraftDueOccurrencesOp . DraftDueOccurrencesRequest <$> optionalDay "--through" a
            (False, [recurring], Just _, Nothing) -> do
                on <- day "--on" a
                pure (book, DraftOccurrenceOp (DraftOccurrenceRequest (T.pack recurring) on amounts))
            _ -> Nothing
    _ -> Nothing


-- | 期首の取崩しの日（@next-year@・@next-period@・日付）。
reverseOnOf :: Text -> Maybe ReverseOnRequest
reverseOnOf = \case
    "next-year" -> Just ReverseNextYear
    "next-period" -> Just ReverseNextPeriod
    word -> ReverseOnDay <$> readMaybe (T.unpack word)


-- | @owl reversal draft|withdraw …@（FR-MGT-004）。下書きまでを作り、確定は @owl post@ で行う。
reversalOperation :: [String] -> Maybe (FilePath, Operation)
reversalOperation = \case
    "draft" : args -> do
        (book, a) <- parsed ["--due"] [] [] args
        fmap (book,) $ case (flag "--due" a, positional a) of
            (True, []) -> Just DraftDueReversalsOp
            (False, [entry]) -> Just (DraftReversalOp (DraftReversalRequest (T.pack entry)))
            _ -> Nothing
    "withdraw" : args -> do
        (book, a) <- parsed [] [] ["--reason"] args
        [entry] <- Just (positional a)
        (book,) . WithdrawReversalOp . WithdrawReversalRequest (T.pack entry) <$> required "--reason" a
    _ -> Nothing


sideOf :: Text -> Maybe Side
sideOf = (`lookup` [("dr", Debit), ("cr", Credit)])


-- | 仕訳辞書の明細 @<科目>[:<補助科目>]:<dr|cr>[:<金額>[:<取引先>]]@。金額は空欄にでき、展開のときに入れる。
templateLineOf :: Text -> Maybe TemplateLineRequest
templateLineOf t = case T.splitOn ":" t of
    account : side : rest | Just s <- sideOf side -> build account Nothing s rest
    account : subaccount : side : rest | Just s <- sideOf side -> build account (Just subaccount) s rest
    _ -> Nothing
    where
        build account subaccount side rest = do
            (amount, counterparty) <- case rest of
                [] -> Just (mempty, Nothing)
                [n] -> Just (n, Nothing)
                [n, cp] -> Just (n, Just cp)
                _ -> Nothing
            guard (not (T.null account))
            TemplateLineRequest account subaccount counterparty side
                <$> if T.null amount then Just Nothing else Just <$> readMaybe (T.unpack amount)


{- | @owl amend <ID> …@：記録の種別（表示形式の接頭辞）で訂正の操作を選ぶ（FR-COR-*、設計書 11.2）。
続く引数は選んだ操作と同じ。

* @JE@：@--method correct|adjust <判断>@（仕訳を訂正・差額修正する判断。@owl decide new@）
* @EVT@：@--correct|--add-info <内容>@（@owl event revise@）
* @DEC@：@<対象>… <判断> --because@（@owl decide supersede@）
* @CLR@：@<科目> --date --to … --reason@（@owl clear correct@）
* @OBS@：@<EVT> --reason@（対応付けた事実を付け替える）
-}
amendOperation :: [String] -> Maybe (FilePath, Operation)
amendOperation = \case
    record : rest -> case takeWhile (/= '-') record of
        "JE" | (before, "--method" : method : after) <- break (== "--method") rest -> do
            option <- lookup method [("correct", "--correct"), ("adjust", "--adjust")]
            decisionOperation (["new", record, option, record] <> before <> after)
        "EVT" -> factEditOperation ("revise" : record : rest)
        "DEC" -> decisionOperation ("supersede" : record : rest)
        "CLR" -> clearOperation ("correct" : record : rest)
        "OBS" -> do
            (book, a) <- parsed [] [] ["--reason"] rest
            fmap (book,) $ case positional a of
                [fact] -> reasoned a (RelinkObservationOp .: RelinkObservationRequest (T.pack record)) fact
                _ -> Nothing
        _ -> Nothing
    [] -> Nothing
    where
        (f .: g) x y = f (g x y)
