-- | 仕訳・訂正・会計判断に渡す、科目・期間・方針・マスタ（設計書 6.7・6.8）。
module Domain.Book.Context.Judgement
    ( correctionContext
    , decisionContext
    , assetContext
    )
where

import Data.Foldable (toList)

import Domain.Book.Context.Period
import Domain.Book.State

import Domain.Assessment qualified as Assessment
import Domain.Asset qualified as Asset
import Domain.Correction qualified as Correction
import Domain.Decision qualified as Decision
import Domain.Ledger.Journal qualified as Journal
import Domain.Period.FiscalYear qualified as Period
import Domain.Policy qualified as Policy


correctionContext :: Journal.Occasion -> BookState -> Correction.CorrectionContext
correctionContext occasion state =
    Correction.CorrectionContext {
        Correction.correctionChart = bookChart state
        , Correction.correctionPeriodOf = findBookPeriod state
        , Correction.correctionOpeningDays = case occasion of
            Journal.Recording -> toList (Period.findFirstDay (bookYears state))
            Journal.Receiving -> map Period.yearStart (Period.fiscalYears (bookYears state))
        , Correction.correctionOccasion = occasion
        , Correction.correctionPolicyOf = \i -> do
            decision <- Decision.findDecision i (bookDecisions state)
            Policy.versionRef
                <$> Policy.applicablePolicy
                    (Decision.inputEffectiveOn (Decision.decisionInput decision))
                    (bookPolicies state)
        , Correction.correctionCounterparties = bookCounterparties state
        , Correction.correctionManagement = bookManagement state
        , Correction.correctionOffices = bookOffices state
        }


assetContext :: Journal.Occasion -> BookState -> Asset.AssetContext
assetContext occasion state = Asset.AssetContext (decisionContext occasion state) (bookDecisions state) occasion


decisionContext :: Journal.Occasion -> BookState -> Decision.DecisionContext
decisionContext occasion state =
    Decision.DecisionContext {
        Decision.decisionFacts = bookFacts state
        , Decision.decisionPolicies = bookPolicies state
        , Decision.otherSubjectExists = flip entityExists state
        , Decision.decisionPostingContext =
            Correction.postingContextFor
                (correctionContext occasion state)
                (bookLedger state)
                (bookClearing state)
        , Decision.decisionLedger = bookLedger state
        , Decision.isConfirmedErrorAssessment = Assessment.isConfirmedError (bookAssessments state)
        , Decision.decisionYears = bookYears state
        }
