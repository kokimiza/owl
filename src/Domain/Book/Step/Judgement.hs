-- | 届いた判断・評価・方針の記録の、やり直し（eyrie の設計書 8.4「会計方針の採用」）。
module Domain.Book.Step.Judgement
    ( redecideDecision
    , redecideAssessment
    , redecidePolicy
    )
where

import Data.Bifunctor (bimap, first)
import Data.Maybe (listToMaybe)

import Domain.Book (BookCommand (..), BookError (..), decideReceived)
import Domain.Book.Context
import Domain.Book.State
import Domain.Book.Step.Asset
import Domain.Book.Step.Writers
import Domain.Event
import Domain.Shared.Id (PolicyRef (..))

import Domain.Assessment qualified as Assessment
import Domain.Asset qualified as Asset
import Domain.Decision qualified as Decision
import Domain.Ledger.Journal qualified as Journal
import Domain.Policy qualified as Policy


type Redecide = BookState -> Either [BookError] [DomainEvent]


{- | 判断の記録。確定は、続く仕訳から転記の指定を組み立て直して、仕訳まで含めてやり直す。

@wroteInSame@ は、その範囲を同じ記録の中で書いたか。差し替えと新しい判断の確定は、一つの記録で行う。
転記キーを自分で決める仕訳のうち、償却は何の・いつの分かを固定資産の規則で確かめる。ほかはまだ対応していないので 'Nothing'。
-}
redecideDecision
    :: (Cell -> Bool) -> Decision.DecisionEvent -> [DomainEvent] -> Maybe Redecide
redecideDecision wroteInSame event following = case event of
    Decision.DecisionProposed recorded -> Just \state ->
        bimap
            (map BookDecisionError)
            (pure . DecisionEvent)
            (Decision.receiveProposal (decisionContext Journal.Receiving state) (bookDecisions state) recorded)
    Decision.DecisionConfirmed i -> case entryFrom i following of
        Just entry
            | Just key <- Journal.postingKey entry
            , Asset.isDepreciationKey key ->
                Just (redecideDepreciation i ((targetFrom following entry) {Decision.targetPostingKey = Just key}))
            | Journal.postingKey entry /= Just (Journal.decisionPostingKey i) -> Nothing
        drafted ->
            Just
                (decideReceived (WriteDecision (Decision.ConfirmDecision i (targetFrom following <$> drafted))))
    Decision.DecisionProposalWithdrawn i reason ->
        Just (decideReceived (WriteDecision (Decision.WithdrawProposal i reason)))
    Decision.DecisionSuperseded old new _ -> Just \state ->
        if wroteInSame (DecisionCell new)
            then
                [DecisionEvent event]
                    <$ first (map BookDecisionError) (Decision.validateSupersession old new (bookDecisions state))
            else Right []


-- | 確定のときに指定した仕訳。訂正では、取り消した仕訳がその前に並ぶ。
targetFrom :: [DomainEvent] -> Journal.JournalEntry -> Decision.JournalTarget
targetFrom following entry =
    Decision.JournalTarget {
        Decision.targetEntry = i
        , Decision.targetKind = Journal.entryKind entry
        , Decision.targetDescription = Journal.description entry
        , Decision.targetPost =
            listToMaybe [() | JournalEvent (Journal.JournalPosted posted _) <- take 1 afterDraft, posted == i]
                == Just ()
        , Decision.targetPostingKey = Nothing
        , Decision.targetReversals =
            [ Journal.entryId e
            | JournalEvent (Journal.JournalDrafted e) <- beforeDraft
            , Journal.ReversalOf _ _ <- [Journal.origin e]
            ]
        , Decision.targetReversalPlan = Journal.reversalPlan entry
        }
    where
        i = Journal.entryId entry
        (beforeDraft, fromDraft) = break (== JournalEvent (Journal.JournalDrafted entry)) following
        afterDraft = drop 1 fromDraft


redecideAssessment
    :: (Cell -> Bool) -> (Milestone -> Bool) -> Assessment.AssessmentEvent -> Redecide
redecideAssessment wroteInSame knew event = case event of
    Assessment.AssessmentProposed recorded -> \state ->
        bimap
            (map BookAssessmentError)
            (pure . AssessmentEvent)
            ( Assessment.receive
                (affectedPeriods knew state)
                ( \ref date ->
                    any ((<= date) . Policy.versionEffectiveFrom) (Policy.findPolicyVersion ref (bookPolicies state))
                )
                recorded
                (bookAssessments state)
            )
    Assessment.AssessmentConfirmed i _ -> decideReceived (WriteAssessment (Assessment.ConfirmAssessment i))
    Assessment.AssessmentWithdrawn i reason -> decideReceived (WriteAssessment (Assessment.WithdrawAssessment i reason))
    Assessment.AssessmentSuperseded old new _ -> \state ->
        if wroteInSame (AssessmentCell new)
            then
                [AssessmentEvent event]
                    <$ first (map BookAssessmentError) (Assessment.validateSupersession old new (bookAssessments state))
            else Right []


redecidePolicy :: Policy.PolicyEvent -> Redecide
redecidePolicy (Policy.PolicyVersionAdopted version) =
    decideReceived
        ( AdoptPolicy
            ( Policy.AdoptPolicyVersion
                policy
                (Policy.versionContent version)
                (Policy.versionEffectiveFrom version)
                (Policy.versionReason version)
            )
        )
    where
        PolicyRef policy _ = Policy.versionRef version
