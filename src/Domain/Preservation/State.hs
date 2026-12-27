-- | 法定保存の状態・イベントと、その反映（設計書 6.20）。
module Domain.Preservation.State
    ( PreservationState (..)
    , emptyPreservation
    , findClassification
    , classificationHistory
    , findObligation
    , findObligationsOf
    , findRecordsOf
    , findDeclaration
    , findAssessment
    , allClassifications
    , allObligations
    , allPreservationRecords
    , allDeclarations
    , allComplianceAssessments
    , findAssessmentsOf
    , PreservationEvent (..)
    , applyEvent
    )
where

import Data.Data (Data)
import Data.Foldable (toList)
import Data.List (sortOn)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict (Map)
import Data.Maybe (mapMaybe)
import Data.Ord (Down (..))
import Data.Set (Set)
import Data.Time.Calendar (Day)
import GHC.Generics (Generic)

import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Domain.LegalRule (LegalRuleRef)
import Domain.Preservation.Classification
import Domain.Preservation.Compliance
import Domain.Preservation.Measure
import Domain.Preservation.Obligation
import Domain.Preservation.Practice
import Domain.Shared.DateRange (DateRange)
import Domain.Shared.Id
import Domain.Shared.Reason (Reason)
import Domain.Storage (VerificationResult (..))
import Domain.Taxpayer (TaxPeriodId)


data PreservationState = PreservationState {
    classifications :: !(Map (Id 'KEvidence) (NonEmpty Classification))
    , obligations :: !(Map ObligationId PreservationObligation)
    , obligationsByEvidence :: !(Map (Id 'KEvidence) (Set ObligationId))
    , records :: !(Map RecordId PreservationRecord)
    , recordsByEvidence :: !(Map (Id 'KEvidence) (Set RecordId))
    , declarations :: !(Map TaxPeriodId (NonEmpty PracticeDeclaration))
    , assessments :: !(Map ComplianceId ComplianceAssessment)
    , assessmentsByEvidence :: !(Map (Id 'KEvidence) (Set ComplianceId))
    }
    deriving stock (Data, Eq, Generic, Show)


emptyPreservation :: PreservationState
emptyPreservation = PreservationState Map.empty Map.empty Map.empty Map.empty Map.empty Map.empty Map.empty Map.empty


findClassification :: Id 'KEvidence -> PreservationState -> Maybe Classification
findClassification e = fmap NonEmpty.head . Map.lookup e . classifications


classificationHistory :: Id 'KEvidence -> PreservationState -> [Classification]
classificationHistory e = maybe [] toList . Map.lookup e . classifications


findObligation :: ObligationId -> PreservationState -> Maybe PreservationObligation
findObligation i = Map.lookup i . obligations


findObligationsOf :: Id 'KEvidence -> PreservationState -> [PreservationObligation]
findObligationsOf e s =
    [ o
    | i <- maybe [] Set.toList (Map.lookup e (obligationsByEvidence s))
    , Just o <- [Map.lookup i (obligations s)]
    ]


findRecordsOf :: Id 'KEvidence -> PreservationState -> [PreservationRecord]
findRecordsOf e s =
    [ r
    | i <- Set.toList (Map.findWithDefault Set.empty e (recordsByEvidence s))
    , Just r <- [Map.lookup i (records s)]
    ]


-- | 課税期間の最新の申告。
findDeclaration :: TaxPeriodId -> PreservationState -> Maybe PracticeDeclaration
findDeclaration p = fmap NonEmpty.head . Map.lookup p . declarations


findAssessment :: ComplianceId -> PreservationState -> Maybe ComplianceAssessment
findAssessment i = Map.lookup i . assessments


-- | すべての保存区分の履歴（証憑ごと、新しい記録が先頭。完全な税務調査向けの出力用）。
allClassifications :: PreservationState -> [(Id 'KEvidence, [Classification])]
allClassifications = map (fmap toList) . Map.toList . classifications


-- | すべての保存義務（義務 ID の順）。
allObligations :: PreservationState -> [PreservationObligation]
allObligations = Map.elems . obligations


-- | すべての保存措置の記録（記録 ID の順）。
allPreservationRecords :: PreservationState -> [PreservationRecord]
allPreservationRecords = Map.elems . records


-- | すべての運用の申告（課税期間ごと、新しい記録が先頭）。
allDeclarations :: PreservationState -> [(TaxPeriodId, [PracticeDeclaration])]
allDeclarations = map (fmap toList) . Map.toList . declarations


-- | すべての法定保存の評価（評価 ID の順）。
allComplianceAssessments :: PreservationState -> [ComplianceAssessment]
allComplianceAssessments = Map.elems . assessments


{- | 証憑の評価（新しい評価が先頭）。

置き換えられていないものを先に、その中を評価した時刻の新しい順に並べる。届いた順では決めないので、どの端末でも同じ順になる。
-}
findAssessmentsOf :: Id 'KEvidence -> PreservationState -> [ComplianceAssessment]
findAssessmentsOf e s = sortOn (\a -> (isReplaced a, Down (complianceEvaluatedAt a, complianceId a))) found
    where
        found =
            [ a
            | i <- Set.toList (Map.findWithDefault Set.empty e (assessmentsByEvidence s))
            , Just a <- [Map.lookup i (assessments s)]
            ]
        replaced = Set.fromList (mapMaybe complianceSupersedes found)
        isReplaced a = Set.member (complianceId a) replaced


data PreservationEvent
    = EvidenceClassified (Id 'KEvidence) Classification
    | ObligationEstablished PreservationObligation
    | RetentionRecalculated ObligationId RetentionRecord
    | -- | 保存期間が過ぎたことを確かめた日を持つ
      ObligationReleased ObligationId Reason Day [LegalRuleRef]
    | InspectionExported DateRange (Id 'KEvidence) VerificationResult
    | PreservationRecorded PreservationRecord
    | PracticeDeclared TaxPeriodId PracticeDeclaration
    | ComplianceAssessed ComplianceAssessment
    deriving stock (Data, Eq, Generic, Show)


applyEvent :: PreservationState -> PreservationEvent -> PreservationState
applyEvent s = \case
    EvidenceClassified e c -> s {classifications = Map.insertWith (<>) e (c :| []) (classifications s)}
    ObligationEstablished o ->
        s {
            obligations = Map.insert (obligationId o) o (obligations s)
            , obligationsByEvidence =
                Map.insertWith
                    Set.union
                    (obligationEvidence o)
                    (Set.singleton (obligationId o))
                    (obligationsByEvidence s)
            }
    RetentionRecalculated i record -> onObligation i (addRetention record)
    ObligationReleased i r day refs -> onObligation i (releaseObligation r day refs)
    InspectionExported {} -> s
    PreservationRecorded r ->
        s {
            records = Map.insert (recordId r) r (records s)
            , recordsByEvidence =
                Map.insertWith Set.union (recordEvidence r) (Set.singleton (recordId r)) (recordsByEvidence s)
            }
    -- 今の申告と同じ申告は、履歴に足さない。並行した同じ申告が、当てる順によって一つにも二つにもならないようにする
    PracticeDeclared p d
        | findDeclaration p s == Just d -> s
        | otherwise -> s {declarations = Map.insertWith (<>) p (d :| []) (declarations s)}
    ComplianceAssessed a ->
        s {
            assessments = Map.insert (complianceId a) a (assessments s)
            , assessmentsByEvidence =
                Map.insertWith
                    Set.union
                    (complianceEvidence a)
                    (Set.singleton (complianceId a))
                    (assessmentsByEvidence s)
            }
    where
        onObligation i f = s {obligations = Map.adjust f i (obligations s)}
