{-# LANGUAGE OrPatterns #-}
{-# LANGUAGE OverloadedRecordDot #-}

-- | 明細の取込の判断。証憑の登録と重複の判定を一つにまとめる。
module Domain.Ingestion.StatementImport
    ( importStatement
    , receiveImport
    )
where

import Control.Applicative ((<|>))
import Data.Bifunctor (first)
import Data.Either (partitionEithers)
import Data.Foldable (find, traverse_)
import Data.List (mapAccumL, sortOn)
import Data.Map.Strict (Map)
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
import Domain.Shared.Digest (ContentHash, ObservationFingerprint)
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
importStatement context state i proposedEvidence input ref account declared fileHeaders rows = do
    profile <- validateImport context state i hash ref account (map fst rows)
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
        headers = usedHeaders profile fileHeaders
        readings =
            zipWith (\n (obs, raw) -> readRow profile headers n obs raw) [profileHeaderRows profile + 1 ..] rows
        batch = ImportBatch i evidence hash ref profile account
    pure
        (events <> [IngestionChanged (importedAs batch headers declared (observations state) const readings)])
    where
        hash = Evidence.eiHash input


{- | 受け取った取込を、記録された読み取りの結果から確かめ直す。

原文と摘要は抹消できるので、中身を見ない。日付・金額・残高・指紋は、記録されたとおりに受け取り、読み方と合うこと、件数・期間・
重複の扱いがそこから決まることを確かめる。原文から読み直した値との食い違いは、原文が残っている端末の点検（@CHK-OBS-04@）が示す。

@knew@ は、書いた人がその取込を知っていたか。重複の元は、知っていた取込の行からだけ選ぶ。知らない取込と重なった行は、
状態の側で決める（"Domain.Ingestion.Overlap"）。証憑は、並行して取り下げられていても断らない。
-}
receiveImport
    :: IngestionContext
    -> (ImportId -> Bool)
    -> ImportBatch
    -> [Observation]
    -> IngestionState
    -> Either [IngestionError] IngestionEvent
receiveImport context knew batch@(ImportBatch i evidence hash ref _ account coverage counts recordedHeaders) imported state = do
    profile <- validateImport context state i hash ref account (map observationId imported)
    case Evidence.findEvidence evidence (importEvidence context) of
        Just original | Evidence.contentHash original == hash -> Right ()
        _ -> Left [ImportEvidenceError (Evidence.EvidenceNotFound evidence)]
    let
        headers = usedHeaders profile recordedHeaders
        readings =
            sortOn
                (either rowErrorNumber numberOf)
                ( map Left (importErrors counts)
                    <> [ Right (observationId row, observationRow row, observationRaw row, observationNormalized row)
                       | row <- imported
                       ]
                )
        prints = Map.fromList [(observationId row, observationFingerprint row) | row <- imported]
        rowNumbers = map (either rowErrorNumber numberOf) readings
    toEither
        ( check
            ( and (zipWith (==) rowNumbers [profileHeaderRows profile + 1 ..])
                && all (isFailureOf profile headers) (importErrors counts)
                && all (\row -> isReadingOf profile headers (observationRaw row) (observationNormalized row)) imported
                && Set.size (Set.fromList (Map.elems prints)) == length imported
            )
            (UnreadableImport (batchSource batch))
        )
    pure
        ( importedAs
            (ImportBatch i evidence hash ref profile account)
            headers
            declared
            (observationsKnowing knew state)
            (\computed i' -> Map.findWithDefault computed i' prints)
            readings
        )
    where
        numberOf (_, n, _, _) = n
        declared = case coverage of
            Just (DeclaredCoverage range) -> Just range
            _ -> Nothing


validateImport
    :: IngestionContext
    -> IngestionState
    -> ImportId
    -> ContentHash
    -> ProfileRef
    -> AccountId
    -> [ObservationId]
    -> Either [IngestionError] ProfileInput
validateImport context state i hash ref account rows =
    toEither $
        maybe (failure [ImportProfileNotFound ref]) ok (findProfile ref state)
            <* check (importAccountExists context account) (ImportAccountNotFound account)
            <* maybe (ok ()) (failure . (: []) . AlreadyImported . importId) sameBatch
            <* check (Map.notMember i (batches state)) (DuplicateImportId i)
            <* traverse_ (\obs -> check (not (isUsed obs)) (DuplicateObservationId obs)) (Map.keys rowIds)
    where
        sameBatch = find (\batch -> batchHash batch == hash && batchProfile batch == ref) (batches state)
        rowIds = Map.fromListWith (+) [(obs, 1 :: Int) | obs <- rows]
        isUsed obs = isJust (findObservation obs state) || Map.findWithDefault 0 obs rowIds > 1


-- | 読めた行：識別子・行番号・原文・読み取った内容。
type Reading = (ObservationId, Int, [Text], NormalizedRow)


readRow :: ProfileInput -> [Text] -> Int -> ObservationId -> RawRow -> Either RowError Reading
readRow profile headers n obs = \case
    UnreadableRow cells reason -> Left (RowError n cells [MalformedRow reason])
    RawRow cells -> (obs,n,cells,) <$> normalizeRow profile headers n cells


-- | 読んだ行から、取込の記録を作る。@known@ は、重複の元になりうる行。@printOf@ は、求めた指紋から行の指紋を選ぶ。
importedAs
    :: (Maybe Coverage -> ImportResult -> [Text] -> ImportBatch)
    -> [Text]
    -> Maybe DateRange
    -> Map ObservationId Observation
    -> (ObservationFingerprint -> ObservationId -> ObservationFingerprint)
    -> [Either RowError Reading]
    -> IngestionEvent
importedAs batchWith headers declared known printOf readings =
    StatementImported (batchWith coverage counts headers) imported
    where
        (errors, normalized) = partitionEithers readings
        i = importId (batchWith Nothing counts headers)
        account = batchAccount (batchWith Nothing counts headers)
        imported = snd (mapAccumL createObservation Map.empty normalized)
        coverage = (DeclaredCoverage <$> declared) <|> inferredCoverage imported
        duplicates = length (filter (not . isOriginal) imported)
        needsReview =
            length
                [ ()
                | observation <- imported
                , observationResolution observation == Unresolved
                , isJust (observationDuplicateCandidate observation)
                ]
        counts =
            ImportResult
                (length readings)
                (length imported - duplicates - needsReview)
                duplicates
                needsReview
                (length errors)
                errors
        originals =
            Map.fromListWith
                min
                [(movementOf row, row.observedId) | row <- Map.elems known, isOriginal row]
        createObservation occurrences (obs, rowNo, raw, normal) =
            ( Map.insert fields (occurrence + 1) occurrences
            , unresolved {resolution = initialResolution, duplicateCandidate = candidate}
            )
            where
                unresolved =
                    Observation {
                        observedId = obs
                        , sourceBatch = i
                        , sourceRow = rowNo
                        , rawCells = raw
                        , normalizedRow = normal
                        , rowFingerprint = printOf computed obs
                        , resolution = Unresolved
                        , duplicateCandidate = Nothing
                        , rejectedFacts = Set.empty
                        }
                fields =
                    ( rowDate normal
                    , rowAmount normal
                    , T.toCaseFold (rowDescription normal)
                    , rowBalance normal
                    )
                occurrence = Map.findWithDefault 0 fields occurrences
                computed = case fields of
                    (date, amount, description, balance) -> fingerprint account date amount description balance occurrence
                candidate = Map.lookup (movementOf unresolved) originals
                initialResolution
                    | Just existing <- candidate, Just _ <- normal.rowBalance = Duplicate existing FingerprintMatch
                    | otherwise = Unresolved
