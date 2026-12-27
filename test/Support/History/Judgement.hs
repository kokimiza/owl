-- | 経済的事実・評価判断・会計判断・仕訳の Tx。
module Support.History.Judgement
    ( judgementSteps
    )
where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (fromMaybe)
import Data.Time.Calendar (fromGregorian)

import Application.Command.Assessment.ConfirmAssessment (confirmAssessment)
import Application.Command.Assessment.ProposeAssessment (proposeAssessment)
import Application.Command.Assessment.SupersedeAssessment (supersedeAssessment)
import Application.Command.Assessment.WithdrawAssessment (withdrawAssessment)
import Application.Command.Decision.ConfirmDecision (confirmDecision)
import Application.Command.Decision.ProposeDecision (proposeDecision)
import Application.Command.Decision.RecordDecision (recordDecision)
import Application.Command.Decision.SupersedeDecision (supersedeDecision)
import Application.Command.Decision.WithdrawProposal (withdrawProposal)
import Application.Command.Fact.ConfirmFact (confirmFact)
import Application.Command.Fact.DiscardDraftFact (discardDraftFact)
import Application.Command.Fact.EditDraftFact (editDraftFact)
import Application.Command.Fact.LinkFacts (linkFacts)
import Application.Command.Fact.RecordFact (recordFact)
import Application.Command.Fact.RetractFact (retractFact)
import Application.Command.Fact.ReviseFact (reviseFact)
import Application.Command.Fact.RevokeFactLink (revokeFactLink)
import Application.Command.Journal.AddJournalLine (addJournalLine)
import Application.Command.Journal.CreateDraftJournal (createDraftJournal)
import Application.Command.Journal.DiscardDraftJournal (discardDraftJournal)
import Application.Command.Journal.EditJournalHeader (editJournalHeader)
import Application.Command.Journal.EditJournalLine (editJournalLine)
import Application.Command.Journal.PostJournal (postJournal)
import Application.Command.Journal.RemoveJournalLine (removeJournalLine)
import Application.Command.Journal.ReverseJournal (reverseJournal)
import Application.Port.Assessment.ConfirmAssessment
import Application.Port.Assessment.ProposeAssessment
import Application.Port.Assessment.SupersedeAssessment
import Application.Port.Assessment.WithdrawAssessment
import Application.Port.Decision.ConfirmDecision
import Application.Port.Decision.ProposeDecision
import Application.Port.Decision.RecordDecision
import Application.Port.Decision.SupersedeDecision
import Application.Port.Decision.WithdrawProposal
import Application.Port.Fact.ConfirmFact
import Application.Port.Fact.DiscardDraftFact
import Application.Port.Fact.EditDraftFact
import Application.Port.Fact.LinkFacts
import Application.Port.Fact.RecordFact
import Application.Port.Fact.RetractFact
import Application.Port.Fact.ReviseFact
import Application.Port.Fact.RevokeFactLink
import Application.Port.Journal.AddJournalLine
import Application.Port.Journal.CreateDraftJournal
import Application.Port.Journal.DiscardDraftJournal
import Application.Port.Journal.EditJournalHeader
import Application.Port.Journal.EditJournalLine
import Application.Port.Journal.PostJournal
import Application.Port.Journal.RemoveJournalLine
import Application.Port.Journal.ReverseJournal
import Application.Port.Resolve.Input
import Application.Port.Resolve.Reference
    ( displayAssessmentIn
    , displayEntryIn
    , resolveAssessment
    , resolveEntry
    )
import Domain.Assessment (FactorKind (..), Materiality (..), QualitativeFactor (..))
import Domain.Book (bookAssessments, bookLedger)
import Domain.Book.Account (Side (..))
import Domain.Fact (FactRelationKind (..), InitialFactStatus (..))
import Domain.Policy (StandardRef (IAS1), Treatment (..))
import Support.AppFixtures (capitalize, draftRequest, errorAssessment, purchaseContent)
import Support.History.Recorder


judgementSteps :: Recorder -> IO ()
judgementSteps r = do
    -- 経済的事実
    discarded <-
        responseRecordedFact <$> commit r "record draft fact" \e s ->
            recordFact e s (RecordFactRequest Nothing purchaseContent AsDraft "請求書に基づき手入力")
    _ <- commit r "edit draft fact" \e s ->
        editDraftFact e s (EditDraftFactRequest discarded purchaseContent {fcAmount = 110000})
    _ <- commit r "discard draft fact" \e s -> discardDraftFact e s (DiscardDraftFactRequest discarded)
    equipment <-
        responseRecordedFact <$> commit r "record fact to confirm" \e s ->
            recordFact e s (RecordFactRequest Nothing purchaseContent AsDraft "請求書に基づき手入力")
    _ <- commit r "confirm fact" \e s -> confirmFact e s (ConfirmFactRequest equipment)
    revised <-
        responseRecordedFact <$> commit r "record fact to revise" \e s ->
            recordFact
                e
                s
                (RecordFactRequest Nothing purchaseContent {fcDescription = "別の購入"} AsConfirmed "手入力")
    _ <- commit r "revise fact" \e s ->
        reviseFact
            e
            s
            (ReviseFactRequest Nothing revised CorrectsRecord purchaseContent {fcAmount = 90000} "金額の誤り")
    factLink <-
        responseFactLink <$> commit r "link facts" \e s ->
            linkFacts e s (LinkFactsRequest revised equipment RelatedTo Nothing)
    _ <- commit r "revoke fact link" \e s -> revokeFactLink e s (RevokeFactLinkRequest factLink "関係の誤り")
    retracted <-
        responseRecordedFact <$> commit r "record fact to retract" \e s ->
            recordFact e s (RecordFactRequest Nothing purchaseContent AsConfirmed "手入力")
    _ <- commit r "retract fact" \e s -> retractFact e s (RetractFactRequest Nothing retracted "二重登録")

    -- 評価判断
    original <- commit r "propose error assessment" \e s ->
        keepId (resolveAssessment . bookAssessments) responseProposedAssessment $
            proposeAssessment e s (ProposeAssessmentRequest (errorAssessment equipment))
    _ <- commit r "confirm assessment" \e s ->
        confirmAssessment e s (ConfirmAssessmentRequest (displayAssessmentIn (bookAssessments s) original))
    assessed <- commit r "supersede assessment" \e s ->
        keepId (resolveAssessment . bookAssessments) responseSupersedingAssessment $
            supersedeAssessment
                e
                s
                ( SupersedeAssessmentRequest
                    (displayAssessmentIn (bookAssessments s) original)
                    (errorAssessment equipment)
                    "回答の見直し"
                )
    withdrawnAssessment <- commit r "propose another assessment" \e s ->
        keepId (resolveAssessment . bookAssessments) responseProposedAssessment $
            proposeAssessment e s (ProposeAssessmentRequest (errorAssessment equipment))
    _ <- commit r "withdraw assessment" \e s ->
        withdrawAssessment
            e
            s
            (WithdrawAssessmentRequest (displayAssessmentIn (bookAssessments s) withdrawnAssessment) "取下げ")
    materiality <- commit r "propose materiality" \e s ->
        keepId (resolveAssessment . bookAssessments) responseProposedAssessment $
            proposeAssessment
                e
                s
                ( ProposeAssessmentRequest
                    ( AssessmentRequest
                        ( MaterialityRequest
                            (displayAssessmentIn (bookAssessments s) assessed :| [])
                            []
                            [MeasureRequest "誤謬の金額" 10000 "税引前利益" 0]
                            [QualitativeFactor Fraud False "不正の兆候なし"]
                            NotMaterial
                        )
                        "重要でない"
                        [IAS1]
                    )
                )
    _ <- commit r "confirm materiality" \e s ->
        confirmAssessment
            e
            s
            (ConfirmAssessmentRequest (displayAssessmentIn (bookAssessments s) materiality))

    -- 会計判断
    withdrawn <-
        responseProposedDecision <$> commit r "propose decision to withdraw" \e s ->
            proposeDecision e s (ProposeDecisionRequest (capitalize equipment))
    _ <- commit r "withdraw proposal" \e s -> withdrawProposal e s (WithdrawProposalRequest withdrawn "取下げ")
    proposal <-
        responseProposedDecision <$> commit r "propose decision" \e s ->
            proposeDecision e s (ProposeDecisionRequest (capitalize equipment))
    acquired <- commit r "confirm decision" \e s ->
        keepId (\state -> resolveEntry (bookLedger state)) (fromMaybe "" . responseConfirmedEntry) $
            confirmDecision e s (ConfirmDecisionRequest proposal (Just (JournalRequest "機材の購入" True Nothing)))
    _ <- commit r "supersede decision" \e s ->
        supersedeDecision
            e
            s
            ( SupersedeDecisionRequest
                proposal
                (capitalize equipment) {
                    drTreatment = Expense
                    , drOutcome = PostLines (line "5110" Debit 100000 :| [line "2012" Credit 100000])
                    , drReason = Just "少額のため費用処理"
                    , drChange = Just ChangeNone
                    , drPeriodEffects = []
                    , drImpracticable = Nothing
                    }
                "費用処理に変更"
                (Just (JournalRequest "消耗品として費用処理" False Nothing))
            )

    -- 仕訳の訂正方式（誤謬の訂正として）
    let
        amend how lines' s =
            (capitalize equipment) {
                drOutcome = AmendLines (how (displayEntryIn (bookLedger s) acquired)) lines'
                , drEffectiveOn = fromGregorian 2027 2 25
                , drReason = Just "請求書の金額に合わせる"
                , drChange = Just (ChangeErrorCorrection (displayAssessmentIn (bookAssessments s) assessed :| []))
                , drPeriodEffects = []
                , drImpracticable = Nothing
                }
    _ <- commit r "adjust journal" \e s ->
        recordDecision
            e
            s
            ( RecordDecisionRequest
                (amend AdjustEntry (line "2012" Debit 10000 :| [line "1111" Credit 10000]) s)
                (Just (JournalRequest "取得原価の差額修正" True Nothing))
            )
    _ <- commit r "correct journal" \e s ->
        recordDecision
            e
            s
            ( RecordDecisionRequest
                (amend CorrectEntry (line "1111" Debit 80000 :| [line "2012" Credit 80000]) s)
                (Just (JournalRequest "機材の購入（訂正）" True Nothing))
            )

    -- 手入力の仕訳
    manual <-
        responseDraftEntry <$> commit r "create draft journal" \e s -> createDraftJournal e s draftRequest
    added <-
        responseAddedLine <$> commit r "add journal line" \e s ->
            addJournalLine e s (AddJournalLineRequest manual (line "5105" Debit 500))
    _ <- commit r "edit journal line" \e s ->
        editJournalLine e s (EditJournalLineRequest added (line "5105" Debit 400))
    _ <- commit r "remove journal line" \e s -> removeJournalLine e s (RemoveJournalLineRequest added)
    _ <- commit r "edit journal header" \e s ->
        editJournalHeader e s (EditJournalHeaderRequest manual (fromGregorian 2027 2 16) "消耗品の購入（訂正）")
    _ <- commit r "post journal" \e s -> postJournal e s (PostJournalRequest manual [] Nothing)
    abandoned <-
        responseDraftEntry <$> commit r "create draft to discard" \e s -> createDraftJournal e s draftRequest
    _ <- commit r "discard draft journal" \e s -> discardDraftJournal e s (DiscardDraftJournalRequest abandoned)
    twin <-
        responseDraftEntry <$> commit r "create look-alike draft" \e s ->
            createDraftJournal
                e
                s
                draftRequest {cjDate = fromGregorian 2027 2 16, cjDescription = "消耗品の購入（別の店）"}
    _ <- commit r "post look-alike journal" \e s ->
        postJournal e s (PostJournalRequest twin [manual] (Just "別の店での購入"))
    _ <- commit r "reverse journal" \e s ->
        reverseJournal e s (ReverseJournalRequest manual (fromGregorian 2027 2 20) "二重計上" False)
    pure ()
