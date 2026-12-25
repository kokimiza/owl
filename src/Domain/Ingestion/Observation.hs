{-# LANGUAGE OrPatterns #-}
{-# LANGUAGE OverloadedRecordDot #-}

-- | 取り込んだ観測（集約の子）と、その重複の手がかり。
module Domain.Ingestion.Observation
    ( ImportId
    , ObservationId
    , DuplicateBasis (..)
    , Resolution (..)
    , Observation (..)
    , observationId
    , observationBatch
    , observationRow
    , observationRaw
    , observationNormalized
    , observationFingerprint
    , observationResolution
    , observationDuplicateCandidate
    , isOriginal
    , fingerprint
    )
where

import Data.Data (Data)
import Data.Set (Set)
import Data.Text (Text)
import Data.Time.Calendar (Day)
import GHC.Generics (Generic)

import Data.Text qualified as T
import Data.UUID.Types qualified as UUID

import Domain.Book.Account (AccountId)
import Domain.Fact (FactId)
import Domain.Ingestion.Row
import Domain.Shared.Actor (Actor)
import Domain.Shared.Digest (ObservationFingerprint, frameFields, sha256Text)
import Domain.Shared.Id
import Domain.Shared.Money (Money (..))
import Domain.Shared.Reason (Reason)


type ImportId = Id 'KImport


type ObservationId = Id 'KObservation


data DuplicateBasis = FingerprintMatch | UserConfirmedDuplicate Reason
    deriving stock (Data, Eq, Generic, Show)


data Resolution
    = Unresolved
    | Duplicate ObservationId DuplicateBasis
    | Identified FactId Actor Reason
    | Ignored Reason
    deriving stock (Data, Eq, Generic, Show)


data Observation = Observation {
    observedId :: ObservationId
    , sourceBatch :: ImportId
    , sourceRow :: Int
    , rawCells :: [Text]
    , normalizedRow :: NormalizedRow
    , rowFingerprint :: ObservationFingerprint
    , resolution :: Resolution
    , duplicateCandidate :: Maybe ObservationId
    , rejectedFacts :: Set FactId
    }
    deriving stock (Data, Eq, Generic, Show)


observationId :: Observation -> ObservationId
observationId = (.observedId)


observationBatch :: Observation -> ImportId
observationBatch = (.sourceBatch)


observationRow :: Observation -> Int
observationRow = (.sourceRow)


observationRaw :: Observation -> [Text]
observationRaw = (.rawCells)


observationNormalized :: Observation -> NormalizedRow
observationNormalized = (.normalizedRow)


observationFingerprint :: Observation -> ObservationFingerprint
observationFingerprint = (.rowFingerprint)


observationResolution :: Observation -> Resolution
observationResolution = (.resolution)


observationDuplicateCandidate :: Observation -> Maybe ObservationId
observationDuplicateCandidate = (.duplicateCandidate)


isOriginal :: Observation -> Bool
isOriginal observation = case observationResolution observation of
    Duplicate _ _ -> False
    _ -> True


fingerprint :: AccountId -> Day -> Money -> Text -> Maybe Money -> Int -> ObservationFingerprint
fingerprint (Id account) date amount description balance occurrence =
    sha256Text (frameFields fields)
    where
        fields =
            [ UUID.toText account
            , T.show date
            , renderMoney amount
            , description
            , maybe "" renderMoney balance
            , T.show occurrence
            ]
        renderMoney value = T.show (currency value) <> ":" <> T.show (minor value)
