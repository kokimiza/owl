{- | 原本の所在（Storage Location）と検証（Evidence Verification）（設計書 6.21.2〜6.21.3）。

所在の状態は観測した時刻と組で持ち、最も新しい観測で決まる（ST4）。過去の確認を現在の状態として扱わない。
-}
module Domain.Storage.Location
    ( LocationId
    , VerificationId
    , SealedLocator (..)
    , LocationInput (..)
    , Availability (..)
    , Observation (..)
    , ObservationSource (..)
    , VerificationKind (..)
    , requiredOperations
    , FailureReason (..)
    , VerificationResult (..)
    , Verification (..)
    , isPerformed
    , hashConsistent
    , LocationStatus (..)
    , StorageLocation
    , locationId
    , locationInput
    , locationStatus
    , locationObservations
    , locationVerifications
    , isActiveLocation
    , currentObservation
    , lastVerifiedAt
    , registerLocation
    , addVerification
    , addObservation
    , removeLocation
    )
where

import Data.Data (Data)
import Data.List (maximumBy, sortOn)
import Data.List.NonEmpty (NonEmpty, nonEmpty)
import Data.Map.Strict (Map)
import Data.Ord (Down (..), comparing)
import Data.Set (Set)
import Data.Text (Text)
import Data.Time.Clock (UTCTime)
import GHC.Generics (Generic)

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Domain.Shared.Actor (Actor)
import Domain.Shared.Digest (ContentHash)
import Domain.Shared.Id
import Domain.Shared.Reason (Reason)
import Domain.Storage.Provider (StorageId, StorageOperation (..))


type LocationId = Id 'KLocation


type VerificationId = Id 'KVerification


{- | 保存先の中の位置（パス・オブジェクトのキー）を暗号化したもの。平文の位置を会計記録に含めない（FR-STG-002）。
暗号化と復号は Infrastructure が行い、ドメインは中身を解釈しない。
-}
newtype SealedLocator = SealedLocator Text
    deriving stock (Data, Eq, Generic, Show)


data LocationInput = LocationInput {
    locationEvidence :: Id 'KEvidence
    , locationArtifact :: Id 'KArtifact
    , locationStorage :: StorageId
    , locationLocator :: SealedLocator
    , locationCustodian :: Text
    -- ^ 保管者（申告）
    , locationPriority :: Int
    }
    deriving stock (Data, Eq, Generic, Show)


{- | 所在の状態（FR-STG-003）。申告（'Claimed'）と確認（'Verified'）、未接続（'Offline'）と不在（'Missing'）を区別する。

後の構成子ほど重い。同じ時刻に違う状態を観測したら、重い方を今の状態とする。
-}
data Availability = Claimed | Online | Verified | Unknown | Offline | Unreachable | Missing | Corrupted
    deriving stock (Bounded, Data, Enum, Eq, Generic, Ord, Show)


data ObservationSource = Registration | DirectObservation | FromVerification VerificationId
    deriving stock (Data, Eq, Generic, Show)


-- | 観測した状態と時刻。
data Observation = Observation {
    observedAvailability :: Availability
    , observedAt :: UTCTime
    , observationSource :: ObservationSource
    }
    deriving stock (Data, Eq, Generic, Show)


data VerificationKind
    = MetadataRegistered
    | ContentHashVerified
    | StorageObjectExists
    | StorageObjectReadable
    | OriginalFormatReadable
    | RetentionPolicyChecked
    | BackupChecked
    | Searchable
    | RetrievalTested
    deriving stock (Bounded, Data, Enum, Eq, Generic, Show)


-- | 検証の種類に必要な保存先の操作（どれか一つ）。空なら操作に依存しない。
requiredOperations :: VerificationKind -> [StorageOperation]
requiredOperations = \case
    ContentHashVerified -> [ReadObject, VerifyObject]
    StorageObjectExists -> [GetMetadata, ListObjects]
    StorageObjectReadable -> [ReadObject]
    RetentionPolicyChecked -> [CheckRetention]
    RetrievalTested -> [ReadObject]
    OriginalFormatReadable -> [ReadObject]
    MetadataRegistered -> []
    BackupChecked -> []
    Searchable -> []


data FailureReason
    = HashMismatch
    | ObjectNotFound
    | AccessDenied
    | StorageUnreachable
    | ReadError
    | OtherFailure Text
    deriving stock (Data, Eq, Generic, Show)


data VerificationResult
    = Passed
    | Failed FailureReason
    | -- | 実施していない（保存先が対応しない操作など。ST2）
      NotPerformed Text
    deriving stock (Data, Eq, Generic, Show)


-- | 検証の記録（追記のみ）。
data Verification = Verification {
    verificationId :: VerificationId
    , verifiedLocation :: LocationId
    , verificationKind :: VerificationKind
    , verifiedAt :: UTCTime
    , verifiedBy :: Actor
    , verificationMethod :: Text
    , expectedHash :: Maybe ContentHash
    , observedHash :: Maybe ContentHash
    , verificationResult :: VerificationResult
    }
    deriving stock (Data, Eq, Generic, Show)


data LocationStatus
    = ActiveLocation
    | -- | 外した理由。並行して別の理由で外したら、どちらも残す
      Removed (NonEmpty Reason)
    deriving stock (Data, Eq, Generic, Show)


-- | 記録した順は持たない。状態は、観測した時刻で決まる。
data StorageLocation = StorageLocation {
    storedLocationId :: LocationId
    , storedLocationInput :: LocationInput
    , storedRegisteredAt :: UTCTime
    , storedDirectObservations :: Set (UTCTime, Availability)
    , storedVerifications :: Map VerificationId Verification
    , storedRemovals :: Set Reason
    }
    deriving stock (Data, Eq, Generic, Show)


locationId :: StorageLocation -> LocationId
locationId = storedLocationId


locationInput :: StorageLocation -> LocationInput
locationInput = storedLocationInput


locationStatus :: StorageLocation -> LocationStatus
locationStatus = maybe ActiveLocation Removed . nonEmpty . Set.toAscList . storedRemovals


-- | 観測した時刻の新しい順。
locationObservations :: StorageLocation -> [Observation]
locationObservations = sortOn (Down . recency) . observationsOf


-- | 登録・直接の観測・検証から導く観測。順は決めない。
observationsOf :: StorageLocation -> [Observation]
observationsOf l =
    Observation Claimed (storedRegisteredAt l) Registration
        : [Observation a at DirectObservation | (at, a) <- Set.toList (storedDirectObservations l)]
            <> [ Observation a (verifiedAt v) (FromVerification (verificationId v))
               | v <- Map.elems (storedVerifications l)
               , Just a <- [availabilityOf v]
               ]


recency :: Observation -> (UTCTime, Availability)
recency o = (observedAt o, observedAvailability o)


-- | 確かめた時刻の新しい順。
locationVerifications :: StorageLocation -> [Verification]
locationVerifications = sortOn (Down . \v -> (verifiedAt v, verificationId v)) . Map.elems . storedVerifications


isActiveLocation :: StorageLocation -> Bool
isActiveLocation = Set.null . storedRemovals


{- | 現在の状態：観測の時刻が最も新しいもの（ST4）。同じ時刻なら重いもの。
古い成功を後から記録しても、より新しい失敗は上書きされない。
-}
currentObservation :: StorageLocation -> Maybe Observation
currentObservation = fmap (maximumBy (comparing recency)) . nonEmpty . observationsOf


-- | 内容のハッシュの一致を最後に確認した時刻（確認していなければ 'Nothing'）。
lastVerifiedAt :: StorageLocation -> Maybe UTCTime
lastVerifiedAt l = case [ verifiedAt v
                        | v <- Map.elems (storedVerifications l)
                        , verificationKind v == ContentHashVerified
                        , verificationResult v == Passed
                        ] of
    [] -> Nothing
    ts -> Just (maximum ts)


-- | 登録した時点の状態は申告（'Claimed'）。
registerLocation :: LocationId -> LocationInput -> UTCTime -> StorageLocation
registerLocation i input at = StorageLocation i input at Set.empty Map.empty Set.empty


-- | 検証を記録する。所在の状態は、検証の結果からも導く。
addVerification :: Verification -> StorageLocation -> StorageLocation
addVerification v l =
    l {storedVerifications = Map.insert (verificationId v) v (storedVerifications l)}


addObservation :: Availability -> UTCTime -> StorageLocation -> StorageLocation
addObservation a at l = l {storedDirectObservations = Set.insert (at, a) (storedDirectObservations l)}


removeLocation :: Reason -> StorageLocation -> StorageLocation
removeLocation r l = l {storedRemovals = Set.insert r (storedRemovals l)}


isPerformed :: Verification -> Bool
isPerformed v = case verificationResult v of
    NotPerformed _ -> False
    _ -> True


-- | ハッシュの比較と結果の整合：成功ならハッシュが一致し、ハッシュ不一致の失敗なら両方あって異なる。
hashConsistent :: Verification -> Bool
hashConsistent v = case (verificationKind v, verificationResult v) of
    (ContentHashVerified, Passed) -> case (expectedHash v, observedHash v) of
        (Just e, Just o) -> e == o
        _ -> False
    (_, Failed HashMismatch) -> case (expectedHash v, observedHash v) of
        (Just e, Just o) -> e /= o
        _ -> False
    _ -> True


-- | 検証の結果から導く所在の状態。状態に関わらない検証は 'Nothing'。
availabilityOf :: Verification -> Maybe Availability
availabilityOf v = case (verificationKind v, verificationResult v) of
    (ContentHashVerified, Passed) -> Just Verified
    (StorageObjectExists, Passed) -> Just Online
    (StorageObjectReadable, Passed) -> Just Online
    (_, Failed HashMismatch) -> Just Corrupted
    (_, Failed ObjectNotFound) -> Just Missing
    (_, Failed StorageUnreachable) -> Just Unreachable
    (_, Failed AccessDenied) -> Just Unreachable
    (_, Failed ReadError) -> Just Unknown
    (_, Failed (OtherFailure _)) -> Just Unknown
    _ -> Nothing
