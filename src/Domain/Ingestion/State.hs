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
    , findObservationOn
    , isReopened
    , observationsKnowing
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
    , adoptWording
    )
where

import Data.Data (Data)
import Data.List (sortOn)
import Data.Map.Strict (Map)
import Data.Set (Set)
import Data.Text (Text)
import GHC.Generics (Generic)

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Domain.Book.Account (AccountId)
import Domain.Fact (FactId)
import Domain.Ingestion.Batch
import Domain.Ingestion.Observation
import Domain.Ingestion.Overlap (settleOverlap)
import Domain.Ingestion.Profile
import Domain.Ingestion.Row (rowDate)
import Domain.Shared.Actor (Actor)
import Domain.Shared.Occasion (Occasion (..))
import Domain.Shared.Reason (Reason)

import Domain.Evidence qualified as Evidence


data IngestionState = IngestionState {
    profiles :: !(Map ProfileRef ProfileInput)
    , batches :: !(Map ImportId ImportBatch)
    , recordedRows :: !(Map ObservationId Observation)
    -- ^ 記録されたとおりの行
    , reopenedRows :: !(Set ObservationId)
    -- ^ 利用者が未処理に戻した行
    , sameMovements :: !(Map Movement (Set ObservationId))
    , observations :: !(Map ObservationId Observation)
    -- ^ 並行して取り込んだ同じ入出金の扱いを付けた行（'settleOverlap'）
    }
    deriving stock (Data, Eq, Generic, Show)


emptyIngestion :: IngestionState
emptyIngestion = IngestionState Map.empty Map.empty Map.empty Set.empty Map.empty Map.empty


findImport :: ImportId -> IngestionState -> Maybe ImportBatch
findImport i = Map.lookup i . batches


allImports :: IngestionState -> [ImportBatch]
allImports = Map.elems . batches


-- | 定義済みの取込プロファイルの全版（名前と版の昇順）。
allProfiles :: IngestionState -> [ProfileRef]
allProfiles = Map.keys . profiles


findObservation :: ObservationId -> IngestionState -> Maybe Observation
findObservation i = Map.lookup i . observations


{- | 判断のもとにする行。受け取った記録は、記録されたとおりの行で確かめる。

書いた人の知らない取込が重なって、後から重複の扱いになっていても、断る理由にしない。
-}
findObservationOn :: Occasion -> ObservationId -> IngestionState -> Maybe Observation
findObservationOn = \case
    Recording -> findObservation
    Receiving -> \i -> Map.lookup i . recordedRows


-- | 利用者が未処理に戻した行か。
isReopened :: ObservationId -> IngestionState -> Bool
isReopened i = Set.member i . reopenedRows


-- | ある取込だけを知る人から見た、行。重複の扱いも、その取込だけから決め直す。
observationsKnowing :: (ImportId -> Bool) -> IngestionState -> Map ObservationId Observation
observationsKnowing knew state
    | all knew (Map.keys (batches state)) = observations state
    | otherwise = observations (settleAll state {recordedRows = known, sameMovements = indexed known})
    where
        known = Map.filter (knew . observationBatch) (recordedRows state)
        settleAll kept = settle (Map.keys (sameMovements kept)) kept {observations = Map.empty}


allObservations :: IngestionState -> [Observation]
allObservations = Map.elems . observations


-- | まだ何の事実か決めていない明細（日付の順）。
findUnresolvedObservations :: IngestionState -> [Observation]
findUnresolvedObservations =
    sortOn (rowDate . observationNormalized)
        . filter ((== Unresolved) . observationResolution)
        . allObservations


findBatchObservations :: ImportId -> IngestionState -> [Observation]
findBatchObservations i = filter ((== i) . observationBatch) . allObservations


-- | その名前の取込プロファイルの最新の版。
findLatestProfile :: Text -> IngestionState -> Maybe ProfileRef
findLatestProfile name state = case [ref | ref@(ProfileRef other _) <- allProfiles state, other == name] of
    [] -> Nothing
    refs -> Just (maximum refs)


findProfile :: ProfileRef -> IngestionState -> Maybe ProfileInput
findProfile ref = Map.lookup ref . profiles


data IngestionContext = IngestionContext {
    importEvidence :: Evidence.EvidenceState
    , importAccountExists :: AccountId -> Bool
    , importFactAvailable :: FactId -> Bool
    , importOccasion :: Occasion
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
    | -- | 受け取った取込の行が、見出しと読み方から読み直した結果と合わない
      UnreadableImport Evidence.EvidenceId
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
applyEvent state event = case event of
    ImportProfileDefined ref contents -> state {profiles = Map.insert ref contents (profiles state)}
    StatementImported batch imported ->
        let
            rows = Map.fromList [(observationId row, row) | row <- imported]
            added = indexed rows
        in
            settle
                (Map.keys added)
                state {
                    batches = Map.insert (importId batch) batch (batches state)
                    , recordedRows = Map.union rows (recordedRows state)
                    , sameMovements = Map.unionWith Set.union added (sameMovements state)
                    }
    ObservationIdentified i fact actor reason -> resolved i (Identified fact actor reason) state
    MatchCandidateRejected i fact _ ->
        change i (\row -> row {rejectedFacts = Set.insert fact row.rejectedFacts}) state
    ObservationMarkedDuplicate i existing reason -> resolved i (Duplicate existing (UserConfirmedDuplicate reason)) state
    ObservationIgnored i reason -> resolved i (Ignored reason) state
    ObservationUnresolved i _ ->
        resolved i Unresolved state {reopenedRows = Set.insert i (reopenedRows state)}
    where
        resolved i new = change i (\row -> row {resolution = new})
        change i f kept =
            settle
                (maybe [] (pure . movementOf) (Map.lookup i (recordedRows kept)))
                kept {recordedRows = Map.adjust f i (recordedRows kept)}


{- | 同じ取込を並行して記録した、もう一方の文（原文と摘要など）を示す。読み取った日付・金額と、行の扱いは変えない。
両方の記録は履歴に残る。
-}
adoptWording :: ImportBatch -> [Observation] -> IngestionState -> IngestionState
adoptWording batch rows state =
    settle
        (map movementOf rows)
        state {
            batches = Map.insert (importId batch) batch (batches state)
            , recordedRows = foldl' reworded (recordedRows state) rows
            }
    where
        reworded kept other =
            Map.adjust
                (\row -> row {rawCells = other.rawCells, normalizedRow = other.normalizedRow})
                (observationId other)
                kept


indexed :: Map ObservationId Observation -> Map Movement (Set ObservationId)
indexed rows =
    Map.fromListWith
        Set.union
        [(movementOf row, Set.singleton i) | (i, row) <- Map.toList rows]


-- | その入出金の行の、重複の扱いを決め直す。
settle :: [Movement] -> IngestionState -> IngestionState
settle movements state = state {observations = foldl' put (observations state) movements}
    where
        put rows key =
            foldl'
                (\known row -> Map.insert (observationId row) row known)
                rows
                ( settleOverlap
                    (reopenedRows state)
                    ( Map.elems
                        (Map.restrictKeys (recordedRows state) (Map.findWithDefault Set.empty key (sameMovements state)))
                    )
                )
