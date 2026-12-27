-- | 法定保存の評価の記録（設計書 6.20.4、FR-PRS-005）。
module Domain.Preservation.AssessmentService
    ( recordAssessment
    , Evaluation (..)
    , evaluateCompliance
    )
where

import Data.Foldable (traverse_)
import Data.Maybe (listToMaybe)
import Data.Time.Clock (NominalDiffTime, UTCTime)

import Data.Map.Strict qualified as Map

import Domain.LegalRule (LegalRuleRef, RuleSetVersion)
import Domain.Preservation.Classification
import Domain.Preservation.Compliance
import Domain.Preservation.Context
import Domain.Preservation.Error
import Domain.Preservation.State
import Domain.Shared.Id
import Domain.Shared.Validation (check, toEither)
import Domain.Taxpayer (PeriodProfile (..))


-- | 評価の結果と、その根拠。
data Evaluation = Evaluation {
    evaluatedResult :: ComplianceResult
    , evaluatedRules :: [LegalRuleRef]
    , evaluatedRuleSet :: Maybe RuleSetVersion
    , evaluatedFindings :: [Finding]
    , evaluatedLocations :: [LocationFact]
    }
    deriving stock (Eq, Show)


-- | 証憑の法定保存を、@at@ の時点の前提で評価する。記録はしない。
evaluateCompliance
    :: PreservationContext
    -> UTCTime
    -> NominalDiffTime
    -> Id 'KEvidence
    -> PreservationState
    -> Either [PreservationError] Evaluation
evaluateCompliance context at freshness e state = do
    facts <- requireEvidence context e
    let
        day = factAcquiredOn facts
        taxProfile = profileOn context day
        locations = locationFacts context e
        (result, refs, findings) =
            assessCompliance
                (taxProfile >>= ruleSetOf context . profileRules)
                ComplianceInput {
                    ciClassification = classifiedProfile <$> findClassification e state
                    , ciObligations = findObligationsOf e state
                    , ciRecords = findRecordsOf e state
                    , ciTaxProfile = taxProfile
                    , ciDeclaration = taxProfile >>= \p -> findDeclaration (profilePeriod p) state
                    , ciLocations = locations
                    , ciTransactionDay = day
                    , ciNow = at
                    , ciFreshness = freshness
                    , ciScan = factScan facts
                    , ciDocumentKind = factDocumentKind facts
                    }
    pure (Evaluation result refs (profileRules <$> taxProfile) findings locations)


-- | 証憑の法定保存の評価を記録する。前の評価を置き換えるなら、その証憑の最新の評価に限る。
recordAssessment
    :: PreservationContext
    -> ComplianceId
    -> Id 'KEvidence
    -> UTCTime
    -> NominalDiffTime
    -> Maybe ComplianceId
    -> PreservationState
    -> Either [PreservationError] [PreservationEvent]
recordAssessment context i e at freshness supersedes state = do
    evaluation <- evaluateCompliance context at freshness e state
    toEither $
        check (Map.notMember i (assessments state)) (DuplicateComplianceId i)
            *> traverse_ latest supersedes
    pure
        [ ComplianceAssessed
            ComplianceAssessment {
                complianceId = i
                , complianceEvidence = e
                , complianceResult = evaluatedResult evaluation
                , complianceRules = evaluatedRules evaluation
                , complianceRuleSet = evaluatedRuleSet evaluation
                , complianceFindings = evaluatedFindings evaluation
                , complianceLocations = evaluatedLocations evaluation
                , complianceEvaluatedAt = at
                , complianceSupersedes = supersedes
                }
        ]
    where
        latest c = case findAssessment c state of
            Nothing -> check False (ComplianceNotFound c)
            Just a ->
                check
                    (complianceEvidence a == e && fmap complianceId (listToMaybe (findAssessmentsOf e state)) == Just c)
                    (SupersededNotLatest c)
