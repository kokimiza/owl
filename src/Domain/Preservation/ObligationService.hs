-- | 保存区分・保存義務・保存措置・運用の申告の判断（設計書 6.20.2、6.20.3）。
module Domain.Preservation.ObligationService
    ( classifyEvidence
    , establishObligationFor
    , recalculateRetention
    , releaseExpired
    , recordInspectionExport
    , recordPreservation
    , declarePractice
    , requireActiveObligation
    )
where

import Data.Foldable (traverse_)
import Data.Maybe (isJust, isNothing)
import Data.Time.Calendar (Day)

import Data.Map.Strict qualified as Map

import Domain.LegalRule (ruleSetRules, unknownConditions)
import Domain.Preservation.Classification
import Domain.Preservation.Context
import Domain.Preservation.Error
import Domain.Preservation.Measure
import Domain.Preservation.Obligation
import Domain.Preservation.Practice
import Domain.Preservation.Retention
import Domain.Preservation.RetentionService
import Domain.Preservation.State
import Domain.Shared.DateRange (DateRange)
import Domain.Shared.Id
import Domain.Shared.Reason (Reason)
import Domain.Shared.Text (isBlank)
import Domain.Shared.Validation (check, toEither)
import Domain.Storage (VerificationResult (..))
import Domain.Taxpayer (PeriodProfile (..), TaxPeriodId)


-- | 保存区分を記録する。分類を指定しなければ取得経路から判定し、利用者は「未分類」を選べない。
classifyEvidence
    :: PreservationContext
    -> Id 'KEvidence
    -> Maybe (PreservationProfile, Reason)
    -> PreservationState
    -> Either [PreservationError] [PreservationEvent]
classifyEvidence context e requested state = do
    facts <- requireEvidence context e
    classification <- case requested of
        Nothing -> Right (deriveClassification (factAcquisition facts))
        Just (PendingClassification, _) -> Left [UserClassificationPending]
        Just (profile, r) -> Right (Classification profile (ClassifiedByUser r))
    if (classifiedProfile <$> findClassification e state) == Just (classifiedProfile classification)
        then Left [ClassificationUnchanged e]
        else Right [EvidenceClassified e classification]


-- | 保存義務を設け、保存期間を計算する。法定の保存区分でない証憑には設けない。
establishObligationFor
    :: PreservationContext
    -> ObligationId
    -> Id 'KEvidence
    -> TaxPeriodId
    -> ObligationInput
    -> PreservationState
    -> Either [PreservationError] [PreservationEvent]
establishObligationFor context i e period input state = do
    _ <- requireEvidence context e
    toEither $
        check (isNothing (findObligation i state)) (DuplicateObligationId i)
            *> check
                ((classifiedProfile <$> findClassification e state) /= Just NonStatutoryReference)
                (NotStatutory e)
    record <- computeRetention context period input Nothing
    pure [ObligationEstablished (establishObligation i e period input record)]


-- | 現在の属性と規則で保存期間を計算し直す。変わらなければ記録しない。
recalculateRetention
    :: PreservationContext
    -> ObligationId
    -> Reason
    -> PreservationState
    -> Either [PreservationError] [PreservationEvent]
recalculateRetention context i r state = do
    o <- requireActiveObligation i state
    record <- computeRetention context (obligationPeriod o) (obligationInput o) (Just r)
    let
        previous = latestRetention o
    if recordedResult previous == recordedResult record && recordedInput previous == recordedInput record
        then Left [RetentionUnchanged i]
        else Right [RetentionRecalculated i record]


-- | 保存義務を終える。計算し直して期限を過ぎているときだけ（FR-RET-004）。
releaseExpired
    :: PreservationContext
    -> ObligationId
    -> Reason
    -> Day
    -> PreservationState
    -> Either [PreservationError] [PreservationEvent]
releaseExpired context i r today state = do
    o <- requireActiveObligation i state
    record <- recalculate context o
    case retentionStatus today (recordedResult record) of
        Expired _ -> Right [ObligationReleased i r today (retentionRefs (recordedResult record))]
        status -> Left [ObligationActive i status]


-- | 税務調査向けの出力の記録。原本の内容を確かめられたときだけ、保存措置としても記録する。
recordInspectionExport
    :: PreservationContext
    -> DateRange
    -> Id 'KEvidence
    -> VerificationResult
    -> PreservationRecord
    -> PreservationState
    -> Either [PreservationError] [PreservationEvent]
recordInspectionExport context period e result record state = do
    _ <- requireEvidence context e
    measures <- case result of
        Passed ->
            recordPreservation context record {recordEvidence = e, recordMeasure = ExportedForInspection} state
        _ -> Right []
    pure (InspectionExported period e result : measures)


-- | 実施した保存措置の記録。保存義務・所在は、その証憑のものに限る。
recordPreservation
    :: PreservationContext
    -> PreservationRecord
    -> PreservationState
    -> Either [PreservationError] [PreservationEvent]
recordPreservation context record state = do
    _ <- requireEvidence context (recordEvidence record)
    toEither $
        [PreservationRecorded record]
            <$ ( check (Map.notMember (recordId record) (records state)) (DuplicateRecordId (recordId record))
                    *> check (not (isBlank (recordDetail record))) BlankDetail
                    *> traverse_ (\o -> check (isOwnObligation o) (ObligationOfOtherEvidence o)) (recordObligation record)
                    *> traverse_ (\l -> check (isOwnLocation l) (LocationOfOtherEvidence l)) (recordLocation record)
                    *> regulationRegistered
               )
    where
        isOwnObligation o = (obligationEvidence <$> findObligation o state) == Just (recordEvidence record)
        isOwnLocation l = locationOf context l == Just (recordEvidence record)
        regulationRegistered = case recordMeasure record of
            TamperPrevention (ProcessingRegulation regulation) ->
                check (isJust (evidenceFacts context regulation)) (RegulationEvidenceNotFound regulation)
            _ -> pure ()


-- | 課税期間の運用の申告。採用した規則にある前提にだけ答えられる。
declarePractice
    :: PreservationContext
    -> TaxPeriodId
    -> PracticeDeclaration
    -> Either [PreservationError] [PreservationEvent]
declarePractice context period declaration = do
    profile <- requireProfile context period
    set <- requireRuleSet context (profileRules profile)
    case unknownConditions (ruleSetRules set) (declaredAnswers declaration) of
        [] -> Right [PracticeDeclared period declaration]
        unknown -> Left (map UnknownCondition unknown)


requireActiveObligation
    :: ObligationId -> PreservationState -> Either [PreservationError] PreservationObligation
requireActiveObligation i state = case findObligation i state of
    Nothing -> Left [ObligationNotFound i]
    Just o -> case obligationStatus o of
        Released {} -> Left [ObligationAlreadyReleased i]
        ActiveObligation -> Right o
