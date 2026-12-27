{- | 証憑の保存先と所在（設計書 6.21, FR-STG-*）。

保存先（Storage Provider）、原本の所在（Storage Location）、原本の検証（Evidence Verification）を扱う。
保存先への実際の読み書きは Infrastructure が行い、ここでは結果を事実として受け取って記録する。通信（Network）とは分ける。

所在の状態は観測した時刻と組で持ち、最も新しい観測で決まる（ST4）。過去の確認を現在の状態として扱わない。
'StorageProvider'・'StorageLocation'・'StorageState' の構成子は公開しない。
-}
module Domain.Storage
    ( module Domain.Storage.Provider
    , module Domain.Storage.Location
    , module Domain.Storage.OriginalCheck
    , StorageState
    , emptyStorage
    , findStorage
    , findAllStorage
    , connectStorage
    , findLocation
    , findLocationsOf
    , findActiveLocationsOf
    , findActiveLocationsIn
    , StorageContext (..)
    , StorageCommand (..)
    , StorageEvent (..)
    , commandOf
    , StorageError (..)
    , decide
    , applyEvent
    )
where

import Data.Data (Data)
import Data.Foldable (find, traverse_)
import Data.Map.Strict (Map)
import Data.Maybe (isJust, isNothing)
import Data.Set (Set)
import Data.Time.Calendar (Day)
import Data.Time.Clock (UTCTime)
import GHC.Generics (Generic)

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Domain.Shared.Digest (ContentHash)
import Domain.Shared.Id
import Domain.Shared.Reason (Reason)
import Domain.Shared.Text (isBlank)
import Domain.Shared.Validation (check, toEither)
import Domain.Storage.Location
import Domain.Storage.OriginalCheck
import Domain.Storage.Provider


data StorageState = StorageState {
    providers :: !(Map StorageId StorageProvider)
    , identities :: !(Map StorageIdentity StorageId)
    , locations :: !(Map LocationId StorageLocation)
    , byEvidence :: !(Map (Id 'KEvidence) (Set LocationId))
    , verificationIds :: !(Set VerificationId)
    }
    deriving stock (Data, Eq, Generic, Show)


emptyStorage :: StorageState
emptyStorage = StorageState Map.empty Map.empty Map.empty Map.empty Set.empty


findStorage :: StorageId -> StorageState -> Maybe StorageProvider
findStorage i = Map.lookup i . providers


findAllStorage :: StorageState -> [StorageProvider]
findAllStorage = Map.elems . providers


findLocation :: LocationId -> StorageState -> Maybe StorageLocation
findLocation i = Map.lookup i . locations


-- | 証憑の原本のすべての所在（削除したものを含む）。
findLocationsOf :: Id 'KEvidence -> StorageState -> [StorageLocation]
findLocationsOf e s =
    [l | i <- maybe [] Set.toList (Map.lookup e (byEvidence s)), Just l <- [Map.lookup i (locations s)]]


findActiveLocationsOf :: Id 'KEvidence -> StorageState -> [StorageLocation]
findActiveLocationsOf e = filter isActiveLocation . findLocationsOf e


-- | 保存先にある所在（削除したものを除く）。
findActiveLocationsIn :: StorageId -> StorageState -> [StorageLocation]
findActiveLocationsIn i =
    filter (\l -> isActiveLocation l && locationStorage (locationInput l) == i) . Map.elems . locations


-- | 他の集約を読む判断（証憑の原本・保存義務の評価）。
data StorageContext = StorageContext {
    -- 証憑の原本とそのハッシュ
    artifactOf :: Id 'KEvidence -> Maybe (Id 'KArtifact, ContentHash)
    , isOriginalRedacted :: Id 'KEvidence -> Bool
    -- ^ 原本の抹消を宣言したか。実体が残っていても、開ける所在として登録し直さない（9.15.4）
    , mayRemoveLocation :: Day -> Id 'KEvidence -> Bool
    -- ^ その日に保存義務を評価し直して、所在を削除してよいか（6.20.6 canRelease。ST3）
    , hasSeenRemoval :: LocationId -> Bool
    -- ^ その所在を外した記録を、一つでも知っているか
    }


data StorageCommand
    = RegisterStorage StorageId StorageInput
    | RegisterLocation LocationId LocationInput UTCTime
    | RecordVerification Verification
    | RecordAvailability LocationId Availability UTCTime
    | -- | 保存義務を評価し直す日
      RemoveLocation LocationId Reason Day
    deriving stock (Data, Eq, Generic, Show)


data StorageEvent
    = StorageRegistered StorageId StorageInput
    | LocationRegistered LocationId LocationInput UTCTime
    | EvidenceVerified Verification
    | AvailabilityObserved LocationId Availability UTCTime
    | -- | 外した所在・理由・保存義務を確かめた日
      LocationRemoved LocationId Reason Day
    deriving stock (Data, Eq, Generic, Show)


-- | そのイベントを生む操作。
commandOf :: StorageEvent -> StorageCommand
commandOf = \case
    StorageRegistered i input -> RegisterStorage i input
    LocationRegistered i input at -> RegisterLocation i input at
    EvidenceVerified v -> RecordVerification v
    AvailabilityObserved i availability at -> RecordAvailability i availability at
    LocationRemoved i reason day -> RemoveLocation i reason day


data StorageError
    = DuplicateStorageId StorageId
    | -- | 同じ識別情報の保存先が登録済み（ST6）
      DuplicateStorageIdentity StorageId
    | StorageNotFound StorageId
    | DuplicateLocationId LocationId
    | DuplicateLocation LocationId
    | LocationNotFound LocationId
    | LocationAlreadyRemoved LocationId
    | EvidenceNotFound (Id 'KEvidence)
    | ArtifactMismatch (Id 'KEvidence) (Id 'KArtifact)
    | OriginalAlreadyRedacted (Id 'KEvidence)
    | BlankCustodian
    | DuplicateVerificationId VerificationId
    | -- | 保存先が対応しない操作の結果を成功・失敗として記録しようとした（ST2）
      UnsupportedVerification StorageId VerificationKind
    | -- | 期待するハッシュが原本のハッシュと違う
      UnexpectedExpectedHash VerificationId
    | -- | 成功・失敗とハッシュの比較結果が合わない
      InconsistentHashResult VerificationId
    | -- | 確認済み・不在・破損は検証の記録からだけ導く
      AvailabilityNeedsVerification Availability
    | -- | 保存義務が続く原本の所在は削除できない（E-PRS-002 ObligationActive。ST3）
      ObligationActive (Id 'KEvidence)
    deriving stock (Data, Eq, Generic, Show)


-- | 保存先を使う。同じ保存先（'StorageIdentity'）が登録済みならそれを、なければ @new@ として登録するコマンドを返す。
connectStorage :: StorageId -> StorageInput -> StorageState -> (StorageId, [StorageCommand])
connectStorage new input state = case Map.lookup (identity input) (identities state) of
    Just existing -> (existing, [])
    Nothing -> (new, [RegisterStorage new input])


decide :: StorageContext -> StorageCommand -> StorageState -> Either [StorageError] [StorageEvent]
decide context command state = case command of
    RegisterStorage i input ->
        toEither $
            [StorageRegistered i input]
                <$ ( check (isNothing (findStorage i state)) (DuplicateStorageId i)
                        *> traverse_
                            (check False . DuplicateStorageIdentity)
                            (Map.lookup (identity input) (identities state))
                   )
    RegisterLocation i input at -> case artifactOf context (locationEvidence input) of
        Nothing -> Left [EvidenceNotFound (locationEvidence input)]
        Just (artifact, _) ->
            toEither $
                [LocationRegistered i input at]
                    <$ ( check (isNothing (findLocation i state)) (DuplicateLocationId i)
                            *> check
                                (artifact == locationArtifact input)
                                (ArtifactMismatch (locationEvidence input) (locationArtifact input))
                            *> check
                                (not (isOriginalRedacted context (locationEvidence input)))
                                (OriginalAlreadyRedacted (locationEvidence input))
                            *> check (isStorageKnown (locationStorage input)) (StorageNotFound (locationStorage input))
                            *> check (not (isBlank (locationCustodian input))) BlankCustodian
                            *> traverse_ (check False . DuplicateLocation . locationId) (sameLocation input)
                       )
    RecordVerification v -> withActive (verifiedLocation v) \l ->
        let
            input = locationInput l
            supported =
                maybe
                    False
                    (supportsAny (requiredOperations (verificationKind v)))
                    (findStorage (locationStorage input) state)
            artifactHash = snd <$> artifactOf context (locationEvidence input)
        in
            toEither $
                [EvidenceVerified v]
                    <$ ( check
                            (Set.notMember (verificationId v) (verificationIds state))
                            (DuplicateVerificationId (verificationId v))
                            *> check
                                (supported || not (isPerformed v))
                                (UnsupportedVerification (locationStorage input) (verificationKind v))
                            *> check
                                (all (\h -> Just h == artifactHash) (expectedHash v))
                                (UnexpectedExpectedHash (verificationId v))
                            *> check (hashConsistent v) (InconsistentHashResult (verificationId v))
                       )
    RecordAvailability i availability at -> withActive i \_ ->
        if availability `elem` [Verified, Missing, Corrupted]
            then Left [AvailabilityNeedsVerification availability]
            else Right [AvailabilityObserved i availability at]
    RemoveLocation i r today -> withActive i \l ->
        if mayRemoveLocation context today (locationEvidence (locationInput l))
            then Right [LocationRemoved i r today]
            else Left [ObligationActive (locationEvidence (locationInput l))]
    where
        isStorageKnown s = isJust (findStorage s state)
        withActive i k = case findLocation i state of
            Nothing -> Left [LocationNotFound i]
            Just l
                | isActiveLocation l || not (hasSeenRemoval context i) -> k l
                | otherwise -> Left [LocationAlreadyRemoved i]
        sameLocation input =
            find
                ( \l ->
                    isActiveLocation l
                        && locationStorage (locationInput l) == locationStorage input
                        && locationLocator (locationInput l) == locationLocator input
                )
                (findLocationsOf (locationEvidence input) state)


applyEvent :: StorageState -> StorageEvent -> StorageState
applyEvent s = \case
    StorageRegistered i input ->
        s {
            providers = Map.insert i (registerStorage i input) (providers s)
            , identities = Map.insert (identity input) i (identities s)
            }
    LocationRegistered i input at ->
        s {
            locations = Map.insert i (registerLocation i input at) (locations s)
            , byEvidence = Map.insertWith Set.union (locationEvidence input) (Set.singleton i) (byEvidence s)
            }
    EvidenceVerified v ->
        (on (verifiedLocation v) (addVerification v)) {
            verificationIds = Set.insert (verificationId v) (verificationIds s)
            }
    AvailabilityObserved i a at -> on i (addObservation a at)
    LocationRemoved i r _ -> on i (removeLocation r)
    where
        on i f = s {locations = Map.adjust f i (locations s)}
