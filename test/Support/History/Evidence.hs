-- | 取引・消込・証憑・法令の規則の Tx。支払の事実と、再発行の証憑を返す。
module Support.History.Evidence
    ( evidenceSteps
    )
where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Data.Time.Calendar (fromGregorian)

import Application.Command.Clearing.CancelClearing (cancelClearing)
import Application.Command.Clearing.CorrectClearing (correctClearing)
import Application.Command.Clearing.RecordClearing (recordClearing)
import Application.Command.Contract.LinkContractEvidence (linkContractEvidence)
import Application.Command.Contract.StateCounterpartySchedule (stateCounterpartySchedule)
import Application.Command.Contract.UnlinkContractEvidence (unlinkContractEvidence)
import Application.Command.Contract.WithdrawCounterpartySchedule (withdrawCounterpartySchedule)
import Application.Command.Deadline.CompleteDeadline (completeDeadline)
import Application.Command.Deadline.ReopenDeadline (reopenDeadline)
import Application.Command.Error (requested)
import Application.Command.Evidence.ChangeEvidenceCounterparty (changeEvidenceCounterparty)
import Application.Command.Evidence.ConfirmDocumentFields (confirmDocumentFields)
import Application.Command.Evidence.LinkEvidence (linkEvidence)
import Application.Command.Evidence.RegisterEvidence (registerEvidence)
import Application.Command.Evidence.RevokeWaiver (revokeWaiver)
import Application.Command.Evidence.SupersedeEvidence (supersedeEvidence)
import Application.Command.Evidence.UnlinkEvidence (unlinkEvidence)
import Application.Command.Evidence.WaiveEvidence (waiveEvidence)
import Application.Command.Evidence.WithdrawEvidence (withdrawEvidence)
import Application.Command.LegalRule.AdoptRuleSet (adoptRuleSet)
import Application.Command.Run (commitCommands)
import Application.Command.Transaction.RecordTransaction (recordTransaction)
import Application.Port.Clearing.CancelClearing
import Application.Port.Clearing.CorrectClearing
import Application.Port.Clearing.RecordClearing (RecordClearingResponse (..))
import Application.Port.Contract.LinkContractEvidence
import Application.Port.Contract.StateCounterpartySchedule
    ( StateCounterpartyScheduleRequest (..)
    , StatedPaymentInput (..)
    )
import Application.Port.Contract.UnlinkContractEvidence
import Application.Port.Contract.WithdrawCounterpartySchedule
    ( WithdrawCounterpartyScheduleRequest (..)
    )
import Application.Port.Deadline.CompleteDeadline
import Application.Port.Deadline.ReopenDeadline
import Application.Port.Evidence.ChangeEvidenceCounterparty
import Application.Port.Evidence.ConfirmDocumentFields
import Application.Port.Evidence.LinkEvidence
import Application.Port.Evidence.RegisterEvidence
import Application.Port.Evidence.RevokeWaiver
import Application.Port.Evidence.SupersedeEvidence
import Application.Port.Evidence.UnlinkEvidence
import Application.Port.Evidence.WaiveEvidence
import Application.Port.Evidence.WithdrawEvidence
import Application.Port.LegalRule.AdoptRuleSet (AdoptRuleSetRequest (..))
import Application.Port.Resolve.Error (resolved)
import Application.Port.Resolve.Input
import Application.Port.Resolve.Reference (displayDeadlineKey, resolveContract, resolveEvidence)
import Application.Port.Transaction.RecordTransaction
import Domain.Book (BookCommand (WriteEvidence), BookState, bookContracts, bookEvidence)
import Domain.Deadline (DeadlineCategory (..), DeadlineKey (..))
import Domain.Evidence
    ( DocumentFields (..)
    , EvidenceCommand (RecordDocumentFields)
    , WaiverKind (..)
    , noDocumentFields
    )
import Domain.Shared.Money (Currency (JPY), Money (..))
import Support.AppFixtures (evidenceRequest, payment, purchase, ruleSet)
import Support.History.Recorder


evidenceSteps :: Recorder -> Text -> Text -> Text -> IO (RecordTransactionResponse, Text)
evidenceSteps r supplier lease loan = do
    -- 取引と消込
    bought <- commit r "record purchase" \e s -> recordTransaction e s purchase
    paid <- commit r "record payment" \e s -> recordTransaction e s payment
    let
        allocation amount =
            ClearingRequest {
                crAccount = "2012"
                , crDate = fromGregorian 2027 2 28
                , crAllocations =
                    [AllocationRequest (responseEntry bought <> "/2") (responseEntry paid <> "/1") amount]
                , crMemo = Nothing
                }
    clearing <-
        responseClearing <$> commit r "record clearing" \e s -> recordClearing e s (allocation 60000)
    corrected <-
        responseCorrectingClearing <$> commit r "correct clearing" \e s ->
            correctClearing e s (CorrectClearingRequest clearing (allocation 50000) "金額の誤り")
    _ <- commit r "cancel clearing" \e s -> cancelClearing e s (CancelClearingRequest corrected "消込の誤り")

    -- 証憑
    invoice <-
        responseEvidence <$> commit r "register evidence" \e s -> registerEvidence e s (evidenceRequest 'a')
    evidenceLink <-
        responseLink <$> commit r "link evidence" \e s ->
            linkEvidence e s (LinkEvidenceRequest (responseFact bought) invoice (Just "請求書"))
    _ <- commit r "unlink evidence" \e s -> unlinkEvidence e s (UnlinkEvidenceRequest evidenceLink "誤った関連付け")

    -- 契約書の証憑の紐付けと期限の完了記録
    _ <- commit r "link contract evidence" \e s ->
        linkContractEvidence e s (LinkContractEvidenceRequest lease invoice "契約書を紐付け")
    _ <- commit r "unlink contract evidence" \e s ->
        unlinkContractEvidence e s (UnlinkContractEvidenceRequest lease invoice "別の契約書に差し替え")
    -- 貸付の相手方の予定表（記録・取消）
    _ <- commit r "state counterparty schedule" \e s ->
        stateCounterpartySchedule e s $
            StateCounterpartyScheduleRequest
                loan
                invoice
                (fromGregorian 2027 2 1)
                (StatedPaymentInput 1 (fromGregorian 2027 2 28) 250000 2801 (Just 750000) :| [])
    _ <- commit r "withdraw counterparty schedule" \e s ->
        withdrawCounterpartySchedule e s (WithdrawCounterpartyScheduleRequest loan 1 "別の契約の表")
    _ <- commit r "complete deadline" \e s ->
        completeDeadline
            e
            s
            ( CompleteDeadlineRequest
                (deadlineShown s lease)
                (fromGregorian 2027 4 29)
                (Just "家賃の支払い")
            )
    _ <- commit r "reopen deadline" \e s ->
        reopenDeadline e s (ReopenDeadlineRequest (deadlineShown s lease) "完了日を取り違えた")
    reissued <-
        responseEvidence <$> commit r "register reissue" \e s -> registerEvidence e s (evidenceRequest 'b')
    _ <- commit r "supersede evidence" \e s ->
        supersedeEvidence e s (SupersedeEvidenceRequest invoice reissued "再発行")
    -- 記載事項の抽出にはまだユースケースがない（抽出する仕組みができたら置き換える）
    _ <- commit r "extract document fields" \e s -> do
        i <- requested (resolved (resolveEvidence (bookEvidence s) reissued))
        commitCommands
            e
            s
            (WriteEvidence (RecordDocumentFields i noDocumentFields {dfAmount = Just (Money JPY 110000)}) :| [])
    _ <- commit r "confirm document fields" \e s ->
        confirmDocumentFields
            e
            s
            ( ConfirmDocumentFieldsRequest
                reissued
                (Just (fromGregorian 2027 2 10))
                Nothing
                (Just 110000)
                (Just "機材商事")
                Nothing
                Nothing
                Nothing
                Nothing
                Nothing
            )
    _ <- commit r "link evidence to counterparty" \e s ->
        changeEvidenceCounterparty e s (ChangeEvidenceCounterpartyRequest reissued (Just supplier) "請求元")
    mistaken <-
        responseEvidence <$> commit r "register mistaken" \e s -> registerEvidence e s (evidenceRequest 'd')
    _ <- commit r "withdraw evidence" \e s -> withdrawEvidence e s (WithdrawEvidenceRequest mistaken "誤登録")
    waiver <-
        responseWaiver <$> commit r "waive evidence" \e s ->
            waiveEvidence e s (WaiveEvidenceRequest (responseFact paid) (Plain NotRequired) "銀行振込のため")
    _ <- commit r "revoke waiver" \e s -> revokeWaiver e s (RevokeWaiverRequest waiver "領収書を入手")

    -- 法令の規則
    _ <- commit r "adopt rule set" \e s -> adoptRuleSet e s (AdoptRuleSetRequest (ruleSet "test-2027.1" 1 0.2))
    pure (paid, reissued)


-- | 契約の支払予定の期限の識別子（履歴の組立て用）。
deadlineShown :: BookState -> Text -> Text
deadlineShown state lease =
    displayDeadlineKey
        state
        ( ContractDeadlineKey
            (either (error "lease") id (resolveContract (bookContracts state) lease))
            ContractPayment
            (fromGregorian 2027 4 30)
        )
