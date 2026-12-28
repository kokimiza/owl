-- | 取込・照合・固定資産・確定報告と締めの Tx。
module Support.History.Closing
    ( closingSteps
    )
where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Time.Calendar (fromGregorian)

import Application.Command.Asset.DisposeAsset (disposeAsset)
import Application.Command.Asset.EstablishValuation (establishValuation)
import Application.Command.Asset.MarkAvailable (markAvailable)
import Application.Command.Asset.RegisterResource (registerResource)
import Application.Command.Asset.ReviseEstimate (reviseEstimate)
import Application.Command.Asset.RunDepreciation (runDepreciation)
import Application.Command.Closing.ClosePeriod (closePeriod)
import Application.Command.Closing.ReopenClose (reopenClose)
import Application.Command.Decision.RecordDecision (recordDecision)
import Application.Command.Fact.RecordFact (recordFact)
import Application.Command.Fact.RecordObservedFact (recordObservedFact)
import Application.Command.Ingestion.DefineImportProfile (defineImportProfile)
import Application.Command.Ingestion.IdentifyObservation (identifyObservation)
import Application.Command.Ingestion.IgnoreObservation (ignoreObservation)
import Application.Command.Ingestion.ImportStatement (importStatement)
import Application.Command.Ingestion.MarkDuplicate (markDuplicate)
import Application.Command.Ingestion.RejectCandidate (rejectCandidate)
import Application.Command.Ingestion.UnresolveObservation (unresolveObservation)
import Application.Command.Reconciliation.ConfirmReconciliation (confirmReconciliation)
import Application.Command.Reconciliation.JustifyDifference (justifyDifference)
import Application.Command.Reconciliation.PairItems (pairItems)
import Application.Command.Reconciliation.StartReconciliation (startReconciliation)
import Application.Command.Reconciliation.UnpairItems (unpairItems)
import Application.Command.Reporting.ApproveReport (approveReport)
import Application.Command.Reporting.FinalizeReport (finalizeReport)
import Application.Command.Reporting.IssueReport (issueReport)
import Application.Port.Asset.DisposeAsset
import Application.Port.Asset.MarkAvailable
import Application.Port.Asset.RegisterResource
import Application.Port.Asset.ReviseEstimate
import Application.Port.Asset.RunDepreciation
import Application.Port.Closing.ClosePeriod
import Application.Port.Closing.ReopenClose
import Application.Port.Decision.RecordDecision
import Application.Port.Evidence.RegisterEvidence
import Application.Port.Fact.RecordFact
import Application.Port.Fact.RecordObservedFact
import Application.Port.Ingestion.DefineImportProfile
import Application.Port.Ingestion.IdentifyObservation
import Application.Port.Ingestion.IgnoreObservation
import Application.Port.Ingestion.ImportStatement
import Application.Port.Ingestion.MarkDuplicate
import Application.Port.Ingestion.RejectCandidate
import Application.Port.Ingestion.UnresolveObservation
import Application.Port.Reconciliation.ConfirmReconciliation
import Application.Port.Reconciliation.JustifyDifference
import Application.Port.Reconciliation.PairItems
import Application.Port.Reconciliation.StartReconciliation
import Application.Port.Reconciliation.UnpairItems
import Application.Port.Reporting.ApproveReport (ApproveReportRequest (..))
import Application.Port.Reporting.FinalizeReport
import Application.Port.Reporting.IssueReport (IssueReportRequest (..))
import Application.Port.Resolve.Input
import Application.Port.Transaction.RecordTransaction
import Domain.Book (emptyCheckInputs)
import Domain.Book.Account (Side (..))
import Domain.Evidence (DocumentKind (BankStatement))
import Domain.Fact (FactKind (..), InitialFactStatus (..))
import Domain.Ingestion (RawRow (..))
import Domain.Reconciliation (DifferenceKind (..))
import Domain.Reporting (Issuance (..), IssueChannel (..), ReportBasis (..), ReportKind (..))
import Support.AppFixtures
    ( bankProfile
    , capitalize
    , evidenceRequest
    , purchaseContent
    , resourceRequest
    , statementRequest
    , statementRows
    , valuationRequest
    )
import Support.History.Recorder


closingSteps :: Recorder -> RecordTransactionResponse -> IO ()
closingSteps r paid = do
    -- 取込と同一性判定
    _ <- commit r "define profile" \e s -> defineImportProfile e s (DefineImportProfileRequest "bank" bankProfile)
    statement <- commit r "import statement" \e s -> importStatement e s (statementRequest statementRows)
    (paidRow, interestRow) <- case responseObservations statement of
        [a, b] -> pure (a, b)
        other -> fail ("expected two observations, got " <> show other)
    _ <- commit r "identify observation" \e s ->
        identifyObservation e s (IdentifyObservationRequest paidRow (responseFact paid) "支払と一致")
    _ <- commit r "reject candidate" \e s ->
        rejectCandidate e s (RejectCandidateRequest interestRow (responseFact paid) "金額が異なる")
    again <-
        commit r "import again" \e s ->
            importStatement
                e
                s
                -- 摘要の表記が異なるため、自動では重複と判定されない
                (statementRequest [RawRow ["受取利息", "2027/02/28", "940,001", "1"]]) {
                    isFile = (evidenceRequest 'e') {efKind = BankStatement, efMediaType = "text/csv"}
                    }
    repeated <- case responseObservations again of
        [b] -> pure b
        other -> fail ("expected one observation, got " <> show other)
    _ <- commit r "mark duplicate" \e s ->
        markDuplicate e s (MarkDuplicateRequest repeated interestRow "同じ明細の重複取込")
    _ <- commit r "ignore observation" \e s ->
        ignoreObservation e s (IgnoreObservationRequest interestRow "利息は別途処理")
    _ <- commit r "unresolve observation" \e s ->
        unresolveObservation e s (UnresolveObservationRequest interestRow "改めて処理する")
    _ <- commit r "record observed fact" \e s ->
        recordObservedFact
            e
            s
            ( RecordObservedFactRequest
                Nothing
                (interestRow :| [])
                purchaseContent {fcKind = Receipt, fcDescription = "利息", fcAmount = 1, fcCounterparty = Nothing}
                "明細から記録"
            )

    -- 照合
    reconciliation <-
        responseReconciliation <$> commit r "start reconciliation" \e s ->
            startReconciliation
                e
                s
                ( StartReconciliationRequest
                    "1012"
                    [responseImport statement]
                    (fromGregorian 2027 2 1, fromGregorian 2027 2 28)
                    Nothing
                    Nothing
                )
    let
        pairPayment =
            PairItemsRequest reconciliation paidRow (responseEntry paid <> "/2") Nothing
    _ <- commit r "pair items" \e s -> pairItems e s pairPayment
    _ <- commit r "unpair items" \e s -> unpairItems e s (UnpairItemsRequest reconciliation paidRow "対応の誤り")
    _ <- commit r "pair items again" \e s -> pairItems e s pairPayment
    _ <- commit r "justify difference" \e s ->
        justifyDifference e s (JustifyDifferenceRequest reconciliation interestRow TimingDifference "記帳待ち")
    _ <- commit r "confirm reconciliation" \e s ->
        confirmReconciliation e s (ConfirmReconciliationRequest reconciliation)

    -- 固定資産
    acquisition <-
        responseRecordedFact <$> commit r "record acquisition" \e s ->
            recordFact
                e
                s
                (RecordFactRequest Nothing purchaseContent {fcKind = ResourceAcquisition} AsConfirmed "請求書に基づき手入力")
    resource <-
        responseResource <$> commit r "register resource" \e s ->
            registerResource e s (resourceRequest acquisition) {rgAvailableOn = Nothing}
    _ <- commit r "mark available" \e s ->
        markAvailable e s (MarkAvailableRequest resource (fromGregorian 2027 2 10) "使用を開始")
    capitalization <-
        responseRecordedDecision <$> commit r "capitalize resource" \e s ->
            recordDecision
                e
                s
                ( RecordDecisionRequest
                    (capitalize acquisition) {
                        drOutcome =
                            PostLines
                                ( LineRequest "1111" Debit 100000 Nothing Nothing Nothing (Just resource) Nothing []
                                    :| [LineRequest "2012" Credit 100000 Nothing Nothing Nothing Nothing Nothing []]
                                )
                        }
                    (Just (JournalRequest "機材の購入" True Nothing))
                )
    _ <- commit r "establish valuation" \e s ->
        establishValuation e s (valuationRequest resource capitalization)
    _ <- commit r "depreciate february" \e s ->
        runDepreciation e s (RunDepreciationRequest "2027-02" (fromGregorian 2027 2 28) True)
    _ <- commit r "revise estimate" \e s ->
        reviseEstimate
            e
            s
            (ReviseEstimateRequest resource (fromGregorian 2027 3 1) (EstimateRequest 48 0) "使用見込みの短縮")
    _ <- commit r "depreciate march" \e s ->
        runDepreciation e s (RunDepreciationRequest "2027-03" (fromGregorian 2027 3 31) True)
    disposal <-
        responseRecordedFact <$> commit r "record disposal" \e s ->
            recordFact
                e
                s
                ( RecordFactRequest
                    Nothing
                    purchaseContent {fcKind = ResourceDisposal, fcDescription = "機材の売却", fcAmount = 30000}
                    AsConfirmed
                    "売買契約に基づき手入力"
                )
    _ <- commit r "dispose asset" \e s ->
        disposeAsset
            e
            s
            ( DisposeAssetRequest
                resource
                disposal
                (fromGregorian 2027 3 31)
                30000
                "1011"
                "4102"
                "5199"
                "使用しなくなったため売却"
                True
            )

    -- 確定報告と締め
    ref <-
        responseReport <$> commit r "finalize report" \e s ->
            finalizeReport
                e
                s
                (FinalizeReportRequest TrialBalance (AsOf (fromGregorian 2027 3 31)) PostedOnly Nothing [] Nothing)
    _ <- commit r "approve report" \e s -> approveReport e s (ApproveReportRequest ref (fromGregorian 2027 3 31))
    _ <- commit r "issue report" \e s ->
        issueReport
            e
            s
            (IssueReportRequest ref (Issuance (fromGregorian 2027 4 1) Submission "提出先" Nothing Nothing))
    january <-
        responseClose <$> commitWithAcks r "close january" \acks e s ->
            closePeriod e s (ClosePeriodRequest "2027-01" acks emptyCheckInputs)
    _ <- commit r "reopen january" \e s -> reopenClose e s (ReopenCloseRequest january "訂正のため再開" False)
    pure ()
