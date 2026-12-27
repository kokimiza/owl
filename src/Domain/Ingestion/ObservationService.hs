{-# LANGUAGE OrPatterns #-}
{-# LANGUAGE OverloadedRecordDot #-}

-- | 列の対応の定義と、観測の扱い（どの事実か・重複か・対象外か）の判断。
module Domain.Ingestion.ObservationService
    ( defineProfile
    , identifyObservation
    , rejectCandidate
    , markDuplicate
    , ignoreObservation
    , unresolveObservation
    )
where

import Data.Text (Text)

import Data.Set qualified as Set
import Data.Text qualified as T

import Domain.Fact (FactId)
import Domain.Ingestion.Observation
import Domain.Ingestion.Profile
import Domain.Ingestion.State
import Domain.Shared.Actor (Actor)
import Domain.Shared.Occasion (Occasion (..))
import Domain.Shared.Reason (Reason)
import Domain.Shared.Validation


-- | 列の対応を定める。同じ名前なら新しい版にし、前の版は残す。
defineProfile :: Text -> ProfileInput -> IngestionState -> Either [IngestionError] IngestionEvent
defineProfile raw contents state =
    ImportProfileDefined ref contents
        <$ toEither
            ( check (not (T.null name)) EmptyProfileName
                *> check (profileHeaderRows contents >= 0) InvalidProfileHeaderCount
                *> check (profileDelimiter contents `notElem` ['\r', '\n', '"', '\NUL']) InvalidProfileDelimiter
            )
    where
        name = T.strip raw
        ref = ProfileRef name (maybe 1 (\(ProfileRef _ latest) -> latest + 1) (findLatestProfile name state))


identifyObservation
    :: IngestionContext
    -> ObservationId
    -> FactId
    -> Actor
    -> Reason
    -> IngestionState
    -> Either [IngestionError] IngestionEvent
identifyObservation context i fact actor reason state = do
    _ <- requireUnresolved context i state
    ObservationIdentified i fact actor reason
        <$ toEither (check (importFactAvailable context fact) (ImportFactUnavailable fact))


rejectCandidate
    :: IngestionContext
    -> ObservationId
    -> FactId
    -> Reason
    -> IngestionState
    -> Either [IngestionError] IngestionEvent
rejectCandidate context i fact reason state = do
    observation <- requireUnresolved context i state
    MatchCandidateRejected i fact reason
        <$ toEither
            ( check (importFactAvailable context fact) (ImportFactUnavailable fact)
                *> check (Set.notMember fact observation.rejectedFacts) (CandidateAlreadyRejected fact)
            )


-- | 重複とする。元の観測が、それ自身ほかの重複であってはならない。
markDuplicate
    :: IngestionContext
    -> ObservationId
    -> ObservationId
    -> Reason
    -> IngestionState
    -> Either [IngestionError] IngestionEvent
markDuplicate context i original reason state = do
    _ <- requireUnresolved context i state
    target <- requireObservation context original state
    ObservationMarkedDuplicate i original reason
        <$ toEither
            ( check (i /= original) (DuplicateSelfReference i)
                *> check (isOriginal target) (DuplicateObservationTarget original)
            )


ignoreObservation
    :: IngestionContext
    -> ObservationId
    -> Reason
    -> IngestionState
    -> Either [IngestionError] IngestionEvent
ignoreObservation context i reason state = ObservationIgnored i reason <$ requireUnresolved context i state


unresolveObservation
    :: IngestionContext
    -> ObservationId
    -> Reason
    -> IngestionState
    -> Either [IngestionError] IngestionEvent
unresolveObservation context i reason state = do
    observation <- requireObservation context i state
    ObservationUnresolved i reason
        <$ toEither
            ( check
                (observationResolution observation /= Unresolved || settledSince)
                (ObservationAlreadyUnresolved i)
            )
    where
        -- 重なった取込で重複の扱いになった行を戻した記録。記録されたとおりの行は、まだ未処理のまま
        settledSince = importOccasion context == Receiving && not (isReopened i state)


requireObservation
    :: IngestionContext -> ObservationId -> IngestionState -> Either [IngestionError] Observation
requireObservation context i =
    maybe (Left [ObservationNotFound i]) Right . findObservationOn (importOccasion context) i


requireUnresolved
    :: IngestionContext -> ObservationId -> IngestionState -> Either [IngestionError] Observation
requireUnresolved context i state = do
    observation <- requireObservation context i state
    observation
        <$ toEither (check (observationResolution observation == Unresolved) (ObservationAlreadyResolved i))
