{-# LANGUAGE OrPatterns #-}
{-# LANGUAGE OverloadedRecordDot #-}

-- | 明細の取込の判断。証憑の登録と重複の判定を一つにまとめる。
module Domain.Ingestion.StatementImport
    ( importStatement
    )
where

import Control.Applicative ((<|>))
import Data.Bifunctor (first)
import Data.Either (partitionEithers)
import Data.Foldable (find, traverse_)
import Data.List (mapAccumL)
import Data.Maybe (isJust)
import Data.Text (Text)

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T

import Domain.Book.Account (AccountId)
import Domain.Ingestion.Batch
import Domain.Ingestion.Observation
import Domain.Ingestion.Profile
import Domain.Ingestion.Row
import Domain.Ingestion.State
import Domain.Master.Counterparty (emptyCounterparties)
import Domain.Shared.DateRange (DateRange)
import Domain.Shared.Occasion (Occasion (..))
import Domain.Shared.Validation

import Domain.Evidence qualified as Evidence


importStatement
    :: IngestionContext
    -> IngestionState
    -> ImportId
    -> Evidence.EvidenceId
    -> Evidence.EvidenceInput
    -> ProfileRef
    -> AccountId
    -> Maybe DateRange
    -> [Text]
    -> [(ObservationId, RawRow)]
    -> Either [IngestionError] [IngestionEffect]
importStatement context state@(IngestionState _ batches observations) i proposedEvidence input ref account declared headers rows = do
    profile <-
        toEither $
            maybe (failure [ImportProfileNotFound ref]) ok (findProfile ref state)
                <* check (importAccountExists context account) (ImportAccountNotFound account)
                <* maybe (ok ()) (failure . (: []) . AlreadyImported . importId) sameBatch
                <* check (Map.notMember i batches) (DuplicateImportId i)
                <* traverse_ (\obs -> check (not (isUsed obs)) (DuplicateObservationId obs)) (Map.keys rowIds)
    (evidence, events) <- case Evidence.findEvidenceByHash hash (importEvidence context) of
        Just existing
            | Evidence.evidenceStatus existing == Evidence.Current -> Right (Evidence.evidenceId existing, [])
            | otherwise -> Left [ImportEvidenceError (Evidence.NotCurrent (Evidence.evidenceId existing))]
        Nothing -> do
            registered <-
                first (map ImportEvidenceError) $
                    Evidence.decide
                        (Evidence.EvidenceContext (const False) (\_ _ -> Nothing) emptyCounterparties Recording)
                        (Evidence.AcquireEvidence proposedEvidence input)
                        (importEvidence context)
            pure (proposedEvidence, map IngestionEvidence registered)
    let
        (errors, normalized) = partitionEithers (zipWith (normalize profile) [profileHeaderRows profile + 1 ..] rows)
    let
        imported = snd (mapAccumL createObservation Map.empty normalized)
    let
        coverage = (DeclaredCoverage <$> declared) <|> inferredCoverage imported
    let
        duplicates = length (filter (not . isOriginal) imported)
    let
        needsReview =
            length
                [ ()
                | observation <- imported
                , observationResolution observation == Unresolved
                , isJust (observationDuplicateCandidate observation)
                ]
    let
        counts =
            ImportResult
                (length rows)
                (length imported - duplicates - needsReview)
                duplicates
                needsReview
                (length errors)
                errors
    let
        batch = ImportBatch i evidence hash ref profile account coverage counts
    pure (events <> [IngestionChanged (StatementImported batch imported)])
    where
        hash = Evidence.eiHash input
        sameBatch =
            find (\(ImportBatch _ _ sourceHash profile _ _ _ _) -> hash == sourceHash && ref == profile) batches
        rowIds = Map.fromListWith (+) [(obs, 1 :: Int) | (obs, _) <- rows]
        isUsed obs = Map.member obs observations || Map.findWithDefault 0 obs rowIds > 1
        normalize profile rowNo (obs, raw) = case raw of
            UnreadableRow cells reason -> Left (RowError rowNo cells [MalformedRow reason])
            RawRow cells -> (obs,rowNo,cells,) <$> normalizeRow profile headers rowNo cells
        originalKeys =
            Map.fromListWith
                min
                [ (observation.rowFingerprint, observation.observedId)
                | observation <- Map.elems observations
                , isOriginal observation
                ]
        createObservation occurrences (obs, rowNo, raw, normalized) =
            ( Map.insert fields (occurrence + 1) occurrences
            , Observation {
                observedId = obs
                , sourceBatch = i
                , sourceRow = rowNo
                , rawCells = raw
                , normalizedRow = normalized
                , rowFingerprint = key
                , resolution = initialResolution
                , duplicateCandidate = candidate
                , rejectedFacts = Set.empty
                }
            )
            where
                fields =
                    ( rowDate normalized
                    , rowAmount normalized
                    , T.toCaseFold (rowDescription normalized)
                    , rowBalance normalized
                    )
                occurrence = Map.findWithDefault 0 fields occurrences
                key = case fields of
                    (date, amount, description, balance) -> fingerprint account date amount description balance occurrence
                candidate = Map.lookup key originalKeys
                initialResolution
                    | Just existing <- candidate, Just _ <- normalized.rowBalance = Duplicate existing FingerprintMatch
                    | otherwise = Unresolved
