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
    , findDoubleIdentifications
    , fingerprint
    , Movement
    , movementOf
    )
where

import Data.Data (Data)
import Data.Maybe (isJust, isNothing, mapMaybe)
import Data.Set (Set)
import Data.Text (Text)
import Data.Time.Calendar (Day)
import GHC.Generics (Generic)

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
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


-- | 同じ入出金かを比べる値：指紋・日付・金額・残高。
type Movement = (ObservationFingerprint, Day, Money, Maybe Money)


{- | その行の入出金。

指紋には摘要が入っていて、摘要を抹消した後は確かめ直せない。日付・金額・残高も比べ、誤った指紋の行が、違う入出金の重複に
ならないようにする。
-}
movementOf :: Observation -> Movement
movementOf row = (rowFingerprint row, rowDate normal, rowAmount normal, rowBalance normal)
    where
        normal = normalizedRow row


{- | 残高まで一致する同じ入出金なのに、別の事実に対応付けた明細（6.4.4）。同じ入出金ごとにまとめる。
一台では取込のときに重複と分かるので、並行して取り込み、それぞれで対応付けたときにだけ起きる。
重複の候補を示したうえで利用者が対応付けた明細は、確かめ済みなので含めない。
-}
findDoubleIdentifications :: [Observation] -> [[ObservationId]]
findDoubleIdentifications rows =
    [ map fst same
    | same <- Map.elems (Map.fromListWith (flip (<>)) (mapMaybe identified rows))
    , Set.size (Set.fromList (map snd same)) > 1
    ]
    where
        identified row = case resolution row of
            Identified fact _ _
                | isJust (rowBalance (normalizedRow row))
                , isNothing (duplicateCandidate row) ->
                    Just (movementOf row, [(observedId row, fact)])
            _ -> Nothing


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
