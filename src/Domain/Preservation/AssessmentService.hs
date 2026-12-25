-- | 法定保存の評価の記録（設計書 6.20.4、FR-PRS-005）。
module Domain.Preservation.AssessmentService
    ( recordAssessment
    )
where

import Data.Foldable (traverse_)
import Data.Maybe (listToMaybe)
import Data.Time.Clock (NominalDiffTime, UTCTime)

import Data.Map.Strict qualified as Map

import Domain.Preservation.Classification
import Domain.Preservation.Compliance
import Domain.Preservation.Context
import Domain.Preservation.Error
import Domain.Preservation.State
import Domain.Shared.Id
import Domain.Shared.Validation (check, toEither)
import Domain.Taxpayer (PeriodProfile (..))


-- | 証憑の法定保存を評価する。前の評価を置き換えるなら、その証憑の最新の評価に限る。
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
    facts <- requireEvidence context e
    toEither $
        check (Map.notMember i (assessments state)) (DuplicateComplianceId i)
            *> traverse_ latest supersedes
    let
        day = factAcquiredOn facts
        taxProfile = profileOn context day
        set = taxProfile >>= ruleSetOf context . profileRules
        input =
            ComplianceInput {
                ciClassification = classifiedProfile <$> findClassification e state
                , ciObligations = findObligationsOf e state
                , ciRecords = findRecordsOf e state
                , ciTaxProfile = taxProfile
                , ciDeclaration = taxProfile >>= \p -> findDeclaration (profilePeriod p) state
                , ciLocations = locationFacts context e
                , ciTransactionDay = day
                , ciNow = at
                , ciFreshness = freshness
                , ciScan = factScan facts
                , ciDocumentKind = factDocumentKind facts
                }
        (result, refs, findings) = assessCompliance set input
    pure
        [ ComplianceAssessed
            ComplianceAssessment {
                complianceId = i
                , complianceEvidence = e
                , complianceResult = result
                , complianceRules = refs
                , complianceRuleSet = profileRules <$> taxProfile
                , complianceFindings = findings
                , complianceLocations = ciLocations input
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
