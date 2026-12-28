-- | 法定保存の評価の記録（設計書 6.20.4、FR-PRS-005）。
module Domain.Preservation.AssessmentService
    ( recordAssessment
    , Premises (..)
    , receiveAssessment
    , verificationFreshness
    , Evaluation (..)
    , evaluateCompliance
    )
where

import Data.Foldable (traverse_)
import Data.Maybe (isJust, listToMaybe)
import Data.Time.Clock (NominalDiffTime, UTCTime, nominalDay)

import Data.Map.Strict qualified as Map

import Domain.LegalRule (LegalRuleRef, RuleSetVersion)
import Domain.Preservation.Classification
import Domain.Preservation.Compliance
import Domain.Preservation.Compliance.Finding (resultOf)
import Domain.Preservation.Context
import Domain.Preservation.Error
import Domain.Preservation.State
import Domain.Shared.Id
import Domain.Shared.Validation (check, toEither)
import Domain.Taxpayer (PeriodProfile (..))


-- | 原本の照合を新しいとみなす長さ。過ぎたものは、照合し直すまで要確認になる（FR-STG-003）。
verificationFreshness :: NominalDiffTime
verificationFreshness = 365 * nominalDay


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
                    , ciUnsearchable = factUnsearchable facts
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
    pure [ComplianceAssessed (assessmentFrom evaluation i e at supersedes)]
    where
        latest c = case findAssessment c state of
            Nothing -> check False (ComplianceNotFound c)
            Just a ->
                check
                    (complianceEvidence a == e && fmap complianceId (listToMaybe (findAssessmentsOf e state)) == Just c)
                    (SupersededNotLatest c)


assessmentFrom
    :: Evaluation
    -> ComplianceId
    -> Id 'KEvidence
    -> UTCTime
    -> Maybe ComplianceId
    -> ComplianceAssessment
assessmentFrom evaluation i e at supersedes =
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


-- | 受け取った評価の前提を、書いた者がどこまで知っていたか。
data Premises
    = AllKnown
    | -- | 知らない変更がある。採用した規則の版かを、引数で確かめる
      ChangedBeside (LegalRuleRef -> Bool)


{- | 受け取った評価の記録。

評価は、書いた時点の前提での計算の写しである。前提をすべて知っていた者の評価は、計算し直して同じになることを求める。
並行して前提が変わった評価は計算し直せないので、断らず、結果が所見から決まることと、参照するものがあることを求める。
今の前提で成り立たない評価は、"Domain.Preservation.Reassessment" が見つけて示す。

置き換える評価は、その証憑のものであればよい。並行した別の評価があると、最新のものではなくなる。
-}
receiveAssessment
    :: PreservationContext
    -> Premises
    -> ComplianceAssessment
    -> PreservationState
    -> Either [PreservationError] [PreservationEvent]
receiveAssessment context premises a state = do
    evaluation <- evaluateCompliance context at verificationFreshness e state
    toEither $
        check (Map.notMember i (assessments state)) (DuplicateComplianceId i)
            *> traverse_ sameEvidence supersedes
    pure case premises of
        AllKnown -> [ComplianceAssessed (assessmentFrom evaluation i e at supersedes)]
        ChangedBeside isAdopted -> [ComplianceAssessed a | isPlausible isAdopted]
    where
        i = complianceId a
        e = complianceEvidence a
        at = complianceEvaluatedAt a
        supersedes = complianceSupersedes a
        sameEvidence c = case findAssessment c state of
            Nothing -> check False (ComplianceNotFound c)
            Just old -> check (complianceEvidence old == e) (SupersededNotLatest c)
        isPlausible isAdopted =
            Just (complianceResult a) == resultFrom (complianceFindings a)
                && all isAdopted (complianceRules a)
                && all (isJust . ruleSetOf context) (complianceRuleSet a)
                && all ((== Just e) . locationOf context . factLocation) (complianceLocations a)


-- | 所見だけから決まる結果。区分のほかに所見がないのは、法定の保存の対象外のときだけである。
resultFrom :: [Finding] -> Maybe ComplianceResult
resultFrom = \case
    [] -> Nothing
    [Satisfied ClassifiedRequirement] -> Just NotApplicable
    findings -> Just (resultOf Nothing findings)
