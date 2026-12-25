{-# LANGUAGE OverloadedRecordDot #-}

-- | 資産の認識と見積りの改訂の判断。
module Domain.Asset.Recognition
    ( validateAssetAccounts
    , validateRecognition
    , validateOpen
    , makeEstimate
    , recordEstimate
    , systemDecision
    , assetDecide
    , applyEffect
    )
where

import Data.Bifunctor (first)
import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (isJust)
import Data.Time.Calendar (Day)

import Data.Set qualified as Set

import Domain.Asset.Resource
import Domain.Asset.State
import Domain.Book.Account (Side (..))
import Domain.Period.FiscalYear (PeriodLookupResult (..), PeriodStatus (..))
import Domain.Shared.Actor (Actor (System))
import Domain.Shared.Change (ChangeCategory (EstimateChange))
import Domain.Shared.Id
import Domain.Shared.Money
import Domain.Shared.Reason (Reason)
import Domain.Shared.Ref (EntityRef (..))
import Domain.Shared.Validation

import Domain.Book.Account qualified as Account
import Domain.Decision qualified as Decision
import Domain.Ledger.Journal qualified as Journal
import Domain.Policy qualified as Policy


validateAssetAccounts :: Journal.PostingContext -> AssetAccounts -> Validation [AssetError] ()
validateAssetAccounts context (AssetAccounts asset accumulated expense) =
    check
        ( Set.size (Set.fromList [asset, accumulated, expense]) == 3
            && typed asset Account.Asset Debit
            && typed accumulated Account.Asset Credit
            && typed expense Account.Expense Debit
        )
        InvalidAssetAccounts
    where
        chart = Journal.chart context
        typed i kind side = case Account.findAccount i chart of
            Just account ->
                Account.derivePostability i chart == Account.Postable
                    && Account.accountType account == kind
                    && Account.deriveNormalSide account == side
            Nothing -> False


validateRecognition
    :: AssetContext
    -> EconomicResource
    -> Decision.DecisionId
    -> AssetAccounts
    -> Money
    -> Validation [AssetError] ()
validateRecognition context resource recognition (AssetAccounts asset _ _) cost =
    case Decision.findDecision recognition (assetDecisions context) of
        Just decision
            | let
                input = Decision.decisionInput decision
            , Decision.decisionStatus decision == Decision.Confirmed
            , Decision.inputKind input == Decision.Recognition
            , Decision.inputTreatment input == Policy.CapitalizePPE
            , any (`elem` allowedSubjects) (Decision.inputSubjects input)
            , Decision.Postings lines' _ <- Decision.decisionOutcome decision ->
                let
                    recognized =
                        sum
                            [ minor (toMoney (Journal.liAmount l))
                            | l <- toList lines'
                            , Journal.liSide l == Debit
                            , Journal.liAccount l == asset
                            , maybe True (== resourceId resource) (Journal.liResource l)
                            ]
                in
                    check (minor cost > 0 && minor cost == recognized) RecognitionCostMismatch
        _ -> failure [InvalidRecognition recognition]
    where
        allowedSubjects = RefResource (resourceId resource) : map RefFact (acquisitionFacts (resourceInput resource))


validateOpen :: Journal.PostingContext -> Day -> Validation [AssetError] ()
validateOpen posting date = case Journal.findPeriodOf posting date of
    InPeriod _ Open -> ok ()
    _ -> failure [AssetPeriodNotOpen date]


makeEstimate
    :: AssetContext
    -> Money
    -> Decision.DecisionId
    -> Day
    -> EstimateInput
    -> Either [AssetError] EstimateVersion
makeEstimate context baseAmount i date inputs = case Policy.applicablePolicy date context.assetDecisionContext.decisionPolicies of
    Nothing -> Left [AssetPolicyUnavailable date]
    Just policy ->
        Right
            ( EstimateVersion
                baseAmount
                i
                date
                (Policy.versionRef policy)
                (Policy.policyRounding (Policy.versionContent policy))
                inputs
            )


recordEstimate
    :: AssetContext
    -> AssetState
    -> ResourceId
    -> EstimateVersion
    -> Maybe Decision.DecisionId
    -> Reason
    -> Either [AssetError] [AssetEffect]
recordEstimate context state i version old reason =
    assetDecide context state $ case old of
        Nothing -> Decision.RecordDecision version.estimateKey input Nothing
        Just previous -> Decision.SupersedeDecision previous version.estimateKey input reason Nothing
    where
        date = version.effectiveFrom
        EstimateInput life residual = version.estimateTerms
        input =
            ( systemDecision
                (RefResource i :| [])
                Decision.Estimate
                Policy.Depreciate
                (Decision.NoPosting Nothing)
                (Just reason)
                date
            ) {
                Decision.inputBasisFacts = [("policy", displayPolicyRef version.policyRef)]
                , Decision.inputChange = EstimateChange <$ old
                , Decision.inputEstimates =
                    [ Decision.EstimateBasis "Useful life" (fromIntegral life) "months" ["Straight-line"] date
                    , Decision.EstimateBasis "Residual value" (fromInteger (minor residual)) "JPY" [] date
                    , Decision.EstimateBasis "Carrying value" (fromInteger version.carryingBase.minor) "JPY" [] date
                    ]
                }


systemDecision
    :: NonEmpty EntityRef
    -> Decision.DecisionKind
    -> Policy.Treatment
    -> Decision.Outcome
    -> Maybe Reason
    -> Day
    -> Decision.DecisionInput
systemDecision subjects kind treatment outcome reason date =
    Decision.DecisionInput
        subjects
        kind
        treatment
        outcome
        reason
        []
        []
        Nothing
        (System "owl-asset/v1")
        date
        date
        False
        Nothing
        []
        Nothing


assetDecide
    :: AssetContext -> AssetState -> Decision.DecisionCommand -> Either [AssetError] [AssetEffect]
assetDecide context state command =
    map AssetDecisionEffect
        <$> first (map AssetDecisionError) (Decision.decide input command (assetDecisions context))
    where
        base = assetDecisionContext context
        input =
            base {
                Decision.otherSubjectExists = \case
                    RefResource i -> isJust (findResource i state)
                    other -> Decision.otherSubjectExists base other
                }


applyEffect :: AssetContext -> AssetEffect -> AssetContext
applyEffect context = \case
    AssetChanged _ -> context
    AssetDecisionEffect (Decision.DecisionChanged event) -> context {assetDecisions = Decision.applyEvent (assetDecisions context) event}
    AssetDecisionEffect (Decision.DecisionJournal event) ->
        let
            decisionContext = assetDecisionContext context
        in
            context {
                assetDecisionContext =
                    decisionContext {
                        Decision.decisionLedger = Journal.applyEvent (Decision.decisionLedger decisionContext) event
                        }
                }
