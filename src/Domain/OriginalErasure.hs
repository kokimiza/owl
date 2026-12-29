{- | 原本を物理削除した事実の、分岐解決に従属しない状態（設計書 9.15.4、9.15.6）。

この状態は会計イベント履歴ではない。外部原本の利用可否と所在ごとの削除完了だけを表す。
署名と暗号化は Infrastructure が検証し、検証済みの値だけをここへ渡す。
-}
module Domain.OriginalErasure
    ( OriginalErasureSealBody (..)
    , OriginalErasureAttestation (..)
    , OriginalErasureSeal (..)
    , OriginalLocationErased (..)
    , OriginalLocationAttestation (..)
    , OriginalErasurePayload (..)
    , OriginalErasureState
    , OriginalErasureTrust (..)
    , OriginalErasureError (..)
    , emptyOriginalErasure
    , unconfirmedOriginalErasure
    , unconfirmOriginalErasure
    , applyOriginalErasureSeal
    , applyOriginalLocationErased
    , sealsOf
    , sealsInOrder
    , nextSealSequence
    , attestationsOf
    , locationAttestationsOf
    , evidenceIsErased
    , originalIsErased
    , pendingLocations
    )
where

import Data.Data (Data)
import Data.List.NonEmpty (NonEmpty)
import Data.Map.Strict (Map)
import Data.Set (Set)
import Data.Time.Clock (UTCTime)
import Data.Word (Word64)
import Data.List (sortOn)
import GHC.Generics (Generic)

import Data.List.NonEmpty qualified as NE
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Domain.Membership (PeerId)
import Domain.Shared.Digest (ContentHash, OriginalErasureSealDigest, TxDigest)
import Domain.Shared.Epoch (Epoch)
import Domain.Shared.Id (Id, Kind (KArtifact, KBook, KEvidence, KTx))
import Domain.Storage.Location (LocationId)


data OriginalErasureSealBody = OriginalErasureSealBody
    { sealId :: OriginalErasureSealDigest
    , sealSequence :: Word64
    , sealBook :: Id 'KBook
    , sealEvidence :: Id 'KEvidence
    , sealArtifact :: Id 'KArtifact
    , sealContentHash :: ContentHash
    , sealDeclarationTx :: Id 'KTx
    , sealDeclarationDigest :: TxDigest
    , sealLocations :: NonEmpty LocationId
    }
    deriving stock (Data, Eq, Generic, Show)


data OriginalErasureAttestation = OriginalErasureAttestation
    { erasureAttestedBy :: PeerId
    , erasureAttestedEpoch :: Epoch
    , erasureAttestedAt :: UTCTime
    }
    deriving stock (Data, Eq, Generic, Ord, Show)


data OriginalErasureSeal = OriginalErasureSeal
    { erasureSealBody :: OriginalErasureSealBody
    , erasureSealAttestation :: OriginalErasureAttestation
    }
    deriving stock (Data, Eq, Generic, Show)


data OriginalLocationErased = OriginalLocationErased
    { erasedSealId :: OriginalErasureSealDigest
    , erasedLocation :: LocationId
    , erasedAttestation :: OriginalLocationAttestation
    }
    deriving stock (Data, Eq, Generic, Show)


data OriginalLocationAttestation = OriginalLocationAttestation
    { locationErasedBy :: PeerId
    , locationErasedEpoch :: Epoch
    , locationErasedAt :: UTCTime
    }
    deriving stock (Data, Eq, Generic, Ord, Show)


-- | Eyrie の付帯物に封じる値。署名はこの値全体に対して行う。
data OriginalErasurePayload
    = ErasureSealPayload OriginalErasureSeal
    | ErasureLocationPayload OriginalLocationErased
    deriving stock (Data, Eq, Generic, Show)


data OriginalErasureTrust = ErasureVerified | ErasureUnconfirmed
    deriving stock (Data, Eq, Generic, Show)


data OriginalErasureState = OriginalErasureState
    { erasureTrust :: OriginalErasureTrust
    , erasureSeals :: Map OriginalErasureSealDigest (OriginalErasureSealBody, Set OriginalErasureAttestation)
    , erasedLocations :: Map (OriginalErasureSealDigest, LocationId) (Set OriginalLocationAttestation)
    }
    deriving stock (Data, Eq, Generic, Show)


data OriginalErasureError
    = DuplicateSealLocation
    | SealIdCollision
    | ConflictingSealForDeclaration
    | SealSequenceGap
    | SealSequenceConflict
    | UnknownErasureSeal
    | LocationOutsideErasureSeal
    deriving stock (Data, Eq, Generic, Show)


emptyOriginalErasure :: OriginalErasureState
emptyOriginalErasure = OriginalErasureState ErasureVerified Map.empty Map.empty


unconfirmedOriginalErasure :: OriginalErasureState
unconfirmedOriginalErasure = emptyOriginalErasure {erasureTrust = ErasureUnconfirmed}


unconfirmOriginalErasure :: OriginalErasureState -> OriginalErasureState
unconfirmOriginalErasure state = state {erasureTrust = ErasureUnconfirmed}


applyOriginalErasureSeal
    :: OriginalErasureSeal
    -> OriginalErasureState
    -> Either OriginalErasureError OriginalErasureState
applyOriginalErasureSeal seal state
    | Set.size locations /= length (NE.toList (sealLocations body)) = Left DuplicateSealLocation
    | Just (earlier, attestations) <- Map.lookup identifier (erasureSeals state) =
        if earlier /= body
            then Left SealIdCollision
            else Right state {
                erasureSeals =
                    Map.insert identifier (earlier, Set.insert (erasureSealAttestation seal) attestations) (erasureSeals state)
                }
    | any conflicts (Map.elems (erasureSeals state)) = Left ConflictingSealForDeclaration
    | sealSequence body /= nextSealSequence state = Left SealSequenceGap
    | any ((== sealSequence body) . sealSequence . fst) (Map.elems (erasureSeals state)) = Left SealSequenceConflict
    | otherwise =
        Right state {
            erasureSeals =
                Map.insert identifier (body, Set.singleton (erasureSealAttestation seal)) (erasureSeals state)
            }
    where
        body = erasureSealBody seal
        identifier = sealId body
        locations = Set.fromList (NE.toList (sealLocations body))
        conflicts (earlier, _) =
            sealDeclarationTx earlier == sealDeclarationTx body
                && sealArtifact earlier == sealArtifact body
                && sealId earlier /= identifier

applyOriginalLocationErased
    :: OriginalLocationErased
    -> OriginalErasureState
    -> Either OriginalErasureError OriginalErasureState
applyOriginalLocationErased erased state = case Map.lookup identifier (erasureSeals state) of
    Nothing -> Left UnknownErasureSeal
    Just (body, _)
        | Set.notMember (erasedLocation erased) (Set.fromList (NE.toList (sealLocations body))) ->
            Left LocationOutsideErasureSeal
        | otherwise ->
            Right state {
                erasedLocations =
                    Map.insertWith
                        Set.union
                        (identifier, erasedLocation erased)
                        (Set.singleton (erasedAttestation erased))
                        (erasedLocations state)
                }
    where
        identifier = erasedSealId erased


sealsOf :: OriginalErasureState -> [OriginalErasureSealBody]
sealsOf = map fst . Map.elems . erasureSeals


sealsInOrder :: OriginalErasureState -> [OriginalErasureSealBody]
sealsInOrder = sortOn sealSequence . sealsOf


nextSealSequence :: OriginalErasureState -> Word64
nextSealSequence state = case map sealSequence (sealsOf state) of
    [] -> 1
    sequences -> maximum sequences + 1


attestationsOf :: OriginalErasureSealDigest -> OriginalErasureState -> Set OriginalErasureAttestation
attestationsOf identifier = maybe Set.empty snd . Map.lookup identifier . erasureSeals


locationAttestationsOf
    :: OriginalErasureSealDigest
    -> LocationId
    -> OriginalErasureState
    -> Set OriginalLocationAttestation
locationAttestationsOf identifier location =
    Map.findWithDefault Set.empty (identifier, location) . erasedLocations


evidenceIsErased :: Id 'KEvidence -> OriginalErasureState -> Bool
evidenceIsErased evidence state =
    erasureTrust state == ErasureUnconfirmed
        || any ((== evidence) . sealEvidence) (sealsOf state)


originalIsErased :: Id 'KEvidence -> Id 'KArtifact -> OriginalErasureState -> Bool
originalIsErased evidence artifact state =
    evidenceIsErased evidence state
        || any (\body -> sealEvidence body == evidence && sealArtifact body == artifact) (sealsOf state)


pendingLocations :: OriginalErasureSealDigest -> OriginalErasureState -> [LocationId]
pendingLocations identifier state = case Map.lookup identifier (erasureSeals state) of
    Nothing -> []
    Just (body, _) ->
        [ location
        | location <- NE.toList (sealLocations body)
        , Set.null (locationAttestationsOf identifier location state)
        ]
