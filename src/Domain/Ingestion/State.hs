{-# LANGUAGE OrPatterns #-}
{-# LANGUAGE OverloadedRecordDot #-}

-- | 取込の集約の状態・文脈・イベント・失敗。
module Domain.Ingestion.State
    ( IngestionState (..)
    , emptyIngestion
    , findImport
    , allImports
    , allProfiles
    , findObservation
    , allObservations
    , findUnresolvedObservations
    , findBatchObservations
    , findProfile
    , findLatestProfile
    , IngestionContext (..)
    , IngestionEvent (..)
    , IngestionEffect (..)
    , IngestionError (..)
    , applyEvent
    )
where

import Data.Data (Data)
import Data.List (sortOn)
import Data.Map.Strict (Map)
import Data.Text (Text)
import GHC.Generics (Generic)

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Domain.Book.Account (AccountId)
import Domain.Fact (FactId)
import Domain.Ingestion.Batch
import Domain.Ingestion.Observation
import Domain.Ingestion.Profile
import Domain.Ingestion.Row (rowDate)
import Domain.Shared.Actor (Actor)
import Domain.Shared.Reason (Reason)

import Domain.Evidence qualified as Evidence


data IngestionState
    = IngestionState
        !(Map ProfileRef ProfileInput)
        !(Map ImportId ImportBatch)
        !(Map ObservationId Observation)
    deriving stock (Data, Eq, Generic, Show)


emptyIngestion :: IngestionState
emptyIngestion = IngestionState Map.empty Map.empty Map.empty


findImport :: ImportId -> IngestionState -> Maybe ImportBatch
findImport i (IngestionState _ batches _) = Map.lookup i batches


allImports :: IngestionState -> [ImportBatch]
allImports (IngestionState _ batches _) = Map.elems batches


-- | 定義済みの取込プロファイルの全版（名前と版の昇順）。
allProfiles :: IngestionState -> [ProfileRef]
allProfiles (IngestionState profiles _ _) = Map.keys profiles


findObservation :: ObservationId -> IngestionState -> Maybe Observation
findObservation i (IngestionState _ _ observations) = Map.lookup i observations


allObservations :: IngestionState -> [Observation]
allObservations (IngestionState _ _ observations) = Map.elems observations


-- | まだ何の事実か決めていない明細（日付の順）。
findUnresolvedObservations :: IngestionState -> [Observation]
findUnresolvedObservations =
    sortOn (rowDate . observationNormalized)
        . filter ((== Unresolved) . observationResolution)
        . allObservations


findBatchObservations :: ImportId -> IngestionState -> [Observation]
findBatchObservations i (IngestionState _ _ observations) =
    filter ((== i) . observationBatch) (Map.elems observations)


-- | その名前の取込プロファイルの最新の版。
findLatestProfile :: Text -> IngestionState -> Maybe ProfileRef
findLatestProfile name state = case [ref | ref@(ProfileRef other _) <- allProfiles state, other == name] of
    [] -> Nothing
    refs -> Just (maximum refs)


findProfile :: ProfileRef -> IngestionState -> Maybe ProfileInput
findProfile ref (IngestionState profiles _ _) = Map.lookup ref profiles


data IngestionContext = IngestionContext {
    importEvidence :: Evidence.EvidenceState
    , importAccountExists :: AccountId -> Bool
    , importFactAvailable :: FactId -> Bool
    }


data IngestionEvent
    = ImportProfileDefined ProfileRef ProfileInput
    | StatementImported ImportBatch [Observation]
    | ObservationIdentified ObservationId FactId Actor Reason
    | MatchCandidateRejected ObservationId FactId Reason
    | ObservationMarkedDuplicate ObservationId ObservationId Reason
    | ObservationIgnored ObservationId Reason
    | ObservationUnresolved ObservationId Reason
    deriving stock (Data, Eq, Generic, Show)


data IngestionEffect = IngestionChanged IngestionEvent | IngestionEvidence Evidence.EvidenceEvent
    deriving stock (Data, Eq, Generic, Show)


data IngestionError
    = EmptyProfileName
    | InvalidProfileHeaderCount
    | InvalidProfileDelimiter
    | ImportProfileNotFound ProfileRef
    | ImportAccountNotFound AccountId
    | AlreadyImported ImportId
    | DuplicateImportId ImportId
    | DuplicateObservationId ObservationId
    | ImportEvidenceError Evidence.EvidenceError
    | ObservationNotFound ObservationId
    | ObservationAlreadyResolved ObservationId
    | ObservationAlreadyUnresolved ObservationId
    | ImportFactUnavailable FactId
    | DuplicateSelfReference ObservationId
    | DuplicateObservationTarget ObservationId
    | CandidateAlreadyRejected FactId
    deriving stock (Data, Eq, Generic, Show)


applyEvent :: IngestionState -> IngestionEvent -> IngestionState
applyEvent (IngestionState profiles batches observations) event = case event of
    ImportProfileDefined ref contents -> IngestionState (Map.insert ref contents profiles) batches observations
    StatementImported batch imported ->
        IngestionState
            profiles
            (Map.insert (importId batch) batch batches)
            (foldl' (\known obs -> Map.insert (observationId obs) obs known) observations imported)
    ObservationIdentified i fact actor reason -> change i (withResolution (Identified fact actor reason))
    MatchCandidateRejected i fact _ ->
        change i (\observation -> observation {rejectedFacts = Set.insert fact observation.rejectedFacts})
    ObservationMarkedDuplicate i existing reason -> change i (withResolution (Duplicate existing (UserConfirmedDuplicate reason)))
    ObservationIgnored i reason -> change i (withResolution (Ignored reason))
    ObservationUnresolved i _ -> change i (withResolution Unresolved)
    where
        change i f = IngestionState profiles batches (Map.adjust f i observations)
        withResolution newResolution observation = observation {resolution = newResolution}
