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
        ref = ProfileRef name (1 + maximum (0 : [n | ProfileRef other n <- allProfiles state, other == name]))


identifyObservation
    :: IngestionContext
    -> ObservationId
    -> FactId
    -> Actor
    -> Reason
    -> IngestionState
    -> Either [IngestionError] IngestionEvent
identifyObservation context i fact actor reason state = do
    _ <- requireUnresolved i state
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
    observation <- requireUnresolved i state
    MatchCandidateRejected i fact reason
        <$ toEither
            ( check (importFactAvailable context fact) (ImportFactUnavailable fact)
                *> check (Set.notMember fact observation.rejectedFacts) (CandidateAlreadyRejected fact)
            )


-- | 重複とする。元の観測が、それ自身ほかの重複であってはならない。
markDuplicate
    :: ObservationId -> ObservationId -> Reason -> IngestionState -> Either [IngestionError] IngestionEvent
markDuplicate i original reason state = do
    _ <- requireUnresolved i state
    target <- requireObservation original state
    ObservationMarkedDuplicate i original reason
        <$ toEither
            ( check (i /= original) (DuplicateSelfReference i)
                *> check (isOriginal target) (DuplicateObservationTarget original)
            )


ignoreObservation
    :: ObservationId -> Reason -> IngestionState -> Either [IngestionError] IngestionEvent
ignoreObservation i reason state = ObservationIgnored i reason <$ requireUnresolved i state


unresolveObservation
    :: ObservationId -> Reason -> IngestionState -> Either [IngestionError] IngestionEvent
unresolveObservation i reason state = do
    observation <- requireObservation i state
    ObservationUnresolved i reason
        <$ toEither (check (observationResolution observation /= Unresolved) (ObservationAlreadyUnresolved i))


requireObservation :: ObservationId -> IngestionState -> Either [IngestionError] Observation
requireObservation i state = maybe (Left [ObservationNotFound i]) Right (findObservation i state)


requireUnresolved :: ObservationId -> IngestionState -> Either [IngestionError] Observation
requireUnresolved i state = do
    observation <- requireObservation i state
    observation
        <$ toEither (check (observationResolution observation == Unresolved) (ObservationAlreadyResolved i))
