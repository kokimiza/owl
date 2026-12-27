{-# LANGUAGE OrPatterns #-}
{-# LANGUAGE OverloadedRecordDot #-}

-- | 外部明細の取込と観測情報の同一性判定（設計書 6.4）。
module Domain.Ingestion
    ( ImportId
    , ObservationId
    , Encoding (..)
    , Column (..)
    , DateFormat (..)
    , AmountColumns (..)
    , NegativeFormat (..)
    , AmountFormat (..)
    , ProfileInput (..)
    , ProfileRef (..)
    , NormalizedRow (..)
    , RawRow (..)
    , RowIssue (..)
    , RowError (..)
    , normalizeRow
    , parseAmount
    , parseDay
    , DuplicateBasis (..)
    , Resolution (..)
    , Observation
    , observationId
    , observationBatch
    , observationRaw
    , observationRow
    , observationNormalized
    , observationFingerprint
    , observationResolution
    , observationDuplicateCandidate
    , findDoubleIdentifications
    , Coverage (..)
    , ImportResult (..)
    , ImportBatch
    , importId
    , batchSource
    , batchProfile
    , isMisread
    , batchAccount
    , batchCoverage
    , batchResult
    , batchHeaders
    , IngestionState
    , emptyIngestion
    , findImport
    , allImports
    , allProfiles
    , findLatestProfile
    , findObservation
    , allObservations
    , findUnresolvedObservations
    , findBatchObservations
    , observationsKnowing
    , findProfile
    , MatchCandidate (..)
    , MatchReason (..)
    , matchCandidates
    , IngestionContext (..)
    , IngestionCommand (..)
    , IngestionEvent (..)
    , IngestionEffect (..)
    , IngestionError (..)
    , decide
    , commandOf
    , receiveImport
    , applyEvent
    , adoptWording
    )
where

import Data.Data (Data)
import Data.Text (Text)
import GHC.Generics (Generic)

import Domain.Book.Account (AccountId)
import Domain.Fact (FactId)
import Domain.Ingestion.Batch
import Domain.Ingestion.Matching
import Domain.Ingestion.Observation
import Domain.Ingestion.ObservationService
import Domain.Ingestion.Profile
import Domain.Ingestion.Row
import Domain.Ingestion.State
import Domain.Ingestion.StatementImport
import Domain.Shared.Actor (Actor)
import Domain.Shared.DateRange (DateRange)
import Domain.Shared.Reason (Reason)

import Domain.Evidence qualified as Evidence


data IngestionCommand
    = DefineImportProfile Text ProfileInput
    | ImportStatement
        ImportId
        Evidence.EvidenceId
        Evidence.EvidenceInput
        ProfileRef
        AccountId
        (Maybe DateRange)
        [Text]
        [(ObservationId, RawRow)]
    | IdentifyObservation ObservationId FactId Actor Reason
    | RejectCandidate ObservationId FactId Reason
    | MarkDuplicate ObservationId ObservationId Reason
    | IgnoreObservation ObservationId Reason
    | UnresolveObservation ObservationId Reason
    deriving stock (Data, Eq, Generic, Show)


decide
    :: IngestionContext -> IngestionCommand -> IngestionState -> Either [IngestionError] [IngestionEffect]
decide context command state = case command of
    DefineImportProfile name contents -> changed (defineProfile name contents state)
    ImportStatement i evidence input profile account coverage headers rows ->
        importStatement context state i evidence input profile account coverage headers rows
    IdentifyObservation i fact actor reason -> changed (identifyObservation context i fact actor reason state)
    RejectCandidate i fact reason -> changed (rejectCandidate context i fact reason state)
    MarkDuplicate i original reason -> changed (markDuplicate context i original reason state)
    IgnoreObservation i reason -> changed (ignoreObservation context i reason state)
    UnresolveObservation i reason -> changed (unresolveObservation context i reason state)
    where
        changed = fmap (pure . IngestionChanged)


-- | 記録からもとの操作を組み立てる。取込は、記録された行から読み直すので、ここでは作らない（'receiveImport'）。
commandOf :: IngestionEvent -> Maybe IngestionCommand
commandOf = \case
    ImportProfileDefined (ProfileRef name _) contents -> Just (DefineImportProfile name contents)
    StatementImported _ _ -> Nothing
    ObservationIdentified i fact actor reason -> Just (IdentifyObservation i fact actor reason)
    MatchCandidateRejected i fact reason -> Just (RejectCandidate i fact reason)
    ObservationMarkedDuplicate i original reason -> Just (MarkDuplicate i original reason)
    ObservationIgnored i reason -> Just (IgnoreObservation i reason)
    ObservationUnresolved i reason -> Just (UnresolveObservation i reason)
