{- | eyrie の記録を、開いた帳簿の器に入れる（packages/eyrie/docs/design/08-owl.md 8.3）。

記録は帳簿のフォルダの @record/@ に置く。仮想帳簿は正本とは別の記録として
@.owl/sandbox/<識別子>/record/@ に置き、正本の記録には書かない。
-}
module Infrastructure.OpenBook.Session.Lineage
    ( recordFolder
    , sandboxRecordFolder
    , deskFor
    , lineageIn
    , verifiedLineageIn
    , pendingInLineage
    , missingRecordKeyNames
    , storeErrorOf
    , noticeChecks
    )
where

import Data.ByteArray.Encoding (Base (Base16), convertToBase)
import Data.Foldable (toList)
import Data.List.NonEmpty (nonEmpty)
import Data.Text (Text)
import Data.Time.Clock (getCurrentTime)
import Data.UUID.Types (UUID)
import Eyrie (Warning (..), localStore)
import System.Directory (doesDirectoryExist)
import System.FilePath ((</>))

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Eyrie qualified
import Steady.Utf8 qualified as Utf8

import Domain.Authority.Recorded (Name (DeviceName))
import Domain.Book (BookId, bookMembership, bookRedactions)
import Domain.Book.Erasure
import Domain.Book.RedactionScope (declaredValues)
import Domain.Book.State (withOriginalErasure)
import Domain.Management.Tags (SandboxId)
import Domain.Membership (Member (..), PeerId, findAllMembers)
import Domain.OriginalErasure
    ( unconfirmOriginalErasure
    , unconfirmedOriginalErasure
    )
import Domain.Redaction (RedactedValue (..), isValueRedacted)
import Domain.Shared.Id (Id (..))
import Infrastructure.Crypto.KeyStore (KeyStore)
import Infrastructure.Lineage.Application (txOf)
import Infrastructure.Lineage.Attesting (principalNamed)
import Infrastructure.Lineage.Chronicle (Chronicle (..))
import Infrastructure.Lineage.KeyRing (Desk (..))
import Infrastructure.Lineage.OriginalErasure (checkErasureCheckpoint, loadOriginalErasure)
import Infrastructure.Lineage.Recording
    ( Notice (..)
    , OpenLineage (..)
    , Trouble (..)
    , lackedKeys
    , lackedToOpen
    , noticed
    , noticesOf
    , openLineageAt
    , readBook
    , recordErasure
    )
import Infrastructure.Store.Identity (identityFile, loadIdentity, loadIdentityOrganization)
import Infrastructure.Store.Layout.Failure (StoreError (..), StoreReason (..))
import Infrastructure.Store.Tx (PendingRedaction (..))
import Query.NetworkPulse (StorageNoticeKind (..), TrustCheck (..))


-- | 正本の記録の置き場。
recordFolder :: FilePath -> FilePath
recordFolder root = root </> "record"


-- | 仮想帳簿の記録の置き場。正本とは別の記録にする。
sandboxRecordFolder :: FilePath -> SandboxId -> FilePath
sandboxRecordFolder root (Id sandbox) = root </> ".owl" </> "sandbox" </> show sandbox </> "record"


deskFor :: KeyStore -> UUID -> BookId -> Desk
deskFor keys peer book = Desk book (Id peer) keys


-- | 宣言と各端末の署名済みの位置から、残る値と待つ理由を求める。
pendingInLineage :: PeerId -> OpenLineage -> Chronicle -> IO [(PendingRedaction, [ErasureHold])]
pendingInLineage peer (OpenLineage r _) chronicle
    | null pending && null declarations = pure []
    | otherwise = do
        heard <- Eyrie.heardWitnesses r
        let
            witnessed = case heard of
                Left _ -> Map.empty
                Right summaries ->
                    Map.fromList
                        [ (memberPeer member, Set.map txOf (Eyrie.testifiedHeads summary))
                        | member <- findAllMembers (bookMembership state)
                        , memberRevokedAt member == Nothing
                        , Just principal <- [principalNamed r (DeviceName (memberPeer member))]
                        , Just summary <- [Map.lookup principal summaries]
                        ]
            branched =
                not (null (beyond chronicle))
                    || Set.size (readUpTo chronicle) /= 1
                    || not (Map.null (Eyrie.waiting r))
            holds = erasureHolds peer witnessed history branched state
            reasons =
                Map.fromList
                    [ ((redactedTx v, redactedSlot v), holds e)
                    | e <- declarations
                    , ErasesValues vs <- [erasureTarget e]
                    , v <- toList vs
                    ]
        pure
            ( [ (WaitingValues (pure slot), Map.findWithDefault [BranchesRemain | branched] slot reasons)
              | slot <- pending
              ]
                <> [ (WaitingOriginal evidence, why)
                   | e <- declarations
                   , ErasesOriginal evidence <- [erasureTarget e]
                   , let
                        why = holds e
                   , not (null why)
                   ]
            )
    where
        state = chronicled chronicle
        history = transcript chronicle
        declarations = declaredErasures history
        pending =
            [ (tx, n)
            | (tx, ns) <- Map.toList (declaredValues (map snd history))
            , Just commit <- [Map.lookup tx (commitIds chronicle)]
            , n <- Set.toList ns
            , isValueRedacted tx n (bookRedactions state)
            , Set.notMember (Eyrie.ValueRef commit n) (readWithout chronicle)
            ]


{- | eyrie の記録を開いて読む。

記録がなければ 'Nothing' で、呼び手は今の保存で開く。記録があるのに開けないときは、
今の保存に落とさず、理由を付けて失敗を返す。古い帳簿が正常に見え、続きを記録すると
帳簿が二つに割れるためである。記録だけがあり識別がない、識別だけがあり記録も
今の保存の帳簿もない、という半端な状態も失敗にする。
-}
lineageIn
    :: KeyStore
    -> UUID
    -> FilePath
    -> Bool
    -- ^ 今の保存に帳簿があるか。識別だけの半端な状態と、記録のない旧帳簿を分ける
    -> IO (Either StoreError (Maybe (OpenLineage, Chronicle, [Notice])))
lineageIn = lineageAt Eyrie.Compared


-- | 検査・バックアップ・復元では端末の写しを読み書きしない。
verifiedLineageIn
    :: KeyStore -> UUID -> FilePath -> IO (Either StoreError (Maybe (OpenLineage, Chronicle, [Notice])))
verifiedLineageIn keys peer root = lineageAt Eyrie.Whole keys peer root False


lineageAt
    :: Eyrie.Depth
    -> KeyStore
    -> UUID
    -> FilePath
    -> Bool
    -> IO (Either StoreError (Maybe (OpenLineage, Chronicle, [Notice])))
lineageAt depth keys peer root storedPresent = do
    identity <- loadIdentity root
    organization <- loadIdentityOrganization root
    present <- doesDirectoryExist (recordFolder root)
    case (present, identity, organization) of
        (False, Right Nothing, _) -> pure (Right Nothing)
        (False, Right (Just _), Right (Just _))
            | storedPresent -> pure (Right Nothing)
            | otherwise -> pure (Left (MissingIdentity (recordFolder root)))
        (False, Right (Just _), _) -> pure (Right Nothing)
        (False, Left failure, _) -> pure (Left failure)
        (True, Right (Just book), Right (Just org)) -> opened book org
        (True, Left failure, _) -> pure (Left failure)
        (True, _, Left failure) -> pure (Left failure)
        (True, _, _) -> pure (Left (MissingIdentity (identityFile root)))
    where
        opened book org = do
            let
                desk = deskFor keys peer book
                store = localStore (recordFolder root)
            lineage <- openLineageAt depth org desk store
            case lineage of
                Left trouble -> pure (Left (storeErrorOf root trouble))
                Right held ->
                    readBook desk held >>= \case
                        Left trouble -> pure (Left (storeErrorOf root trouble))
                        Right chronicle ->
                            loadOriginalErasure store desk held chronicle >>= \case
                                Right erasures ->
                                    checkErasureCheckpoint desk chronicle erasures >>= \case
                                        Right verified -> finish desk store held chronicle verified
                                        Left _ ->
                                            finish
                                                desk
                                                store
                                                (noticed [StorageNotice (ErasureUnchecked 1)] held)
                                                chronicle
                                                (unconfirmOriginalErasure erasures)
                                Left _ ->
                                    let
                                        warned = noticed [StorageNotice (ErasureUnchecked 1)] held
                                        restored =
                                            chronicle {
                                                chronicled =
                                                    withOriginalErasure unconfirmedOriginalErasure (chronicled chronicle)
                                                }
                                    in
                                        pure (Right (Just (warned, restored, noticesOf warned)))

        -- 原本の高水位の確認状態は保ったまま、自由記述の値は各端末の位置の証言で判断する。
        finish desk store held chronicle originals = do
            let
                openedWith lineage current =
                    let
                        restored = current {chronicled = withOriginalErasure originals (chronicled current)}
                    in
                        Right (Just (lineage, restored, noticesOf lineage))
            pending <- pendingInLineage (Id peer) held chronicle
            case nonEmpty
                [ Eyrie.ValueRef commit n
                | (WaitingValues slots, []) <- pending
                , (tx, n) <- toList slots
                , Just commit <- [Map.lookup tx (commitIds chronicle)]
                ] of
                Nothing -> pure (openedWith held chronicle)
                Just refs -> do
                    now <- getCurrentTime
                    recordErasure desk store held now refs >>= \case
                        Left trouble -> pure (Left (storeErrorOf root trouble))
                        Right updated ->
                            readBook desk updated >>= \case
                                Left trouble -> pure (Left (storeErrorOf root trouble))
                                Right after -> pure (openedWith updated after)


{- | eyrie 側の失敗を、今の画面が扱う保存の失敗に言い換える。一箇所だけで行う。

鍵がないことは、壊れていることではない（'KeyAbsent'）。分岐で続きを決められないことは、
末端が動いたことと同じ扱いにし、呼び手が判断をやり直せるようにする。
-}
storeErrorOf :: FilePath -> Trouble -> StoreError
storeErrorOf root = \case
    KeysUnavailable _ -> StoreFailed KeyStoreUnavailableReason
    NoDeviceKey -> KeyAbsent root
    CodeNotSealed _ -> StoreFailed InvalidKeyMaterial
    NotAttached _ -> StoreFailed (ExternalReason "記録の付帯物を読み書きできません")
    trouble
        | let
            keys = lackedToOpen trouble
        , not (Set.null keys) ->
            RecordKeysAbsent (keyNames keys)
    NotOpened _ -> Unreadable (recordFolder root) "記録を開けません"
    IncompleteRecord _ -> Unreadable (recordFolder root) "検証できない記録があります"
    NotRead _ -> Unreadable (recordFolder root) "記録を読めません"
    NotPlanned _ -> StoreFailed (ExternalReason "記録を組み立てられません")
    NotRecorded _ -> Stale [] []
    NotShared _ -> StoreFailed (ExternalReason "ほかの端末とやり取りできません")
    NotShed _ -> StoreFailed (ExternalReason "上限を超えた記録を捨てられません")
    NotAttested _ -> StoreFailed (ExternalReason "証言できません")
    NeedsNewKey _ -> StoreFailed RenewedKeyNotArrived
    RecoverySpent -> StoreFailed RecoveryPackageInvalid
    InConflict -> Stale [] []


{- | 注意を、画面が流す確認の形にする。注意の種類を落とさない。

保存の注意は、関係する件数だけを添える。記録の名前や失敗の詳細は画面に出さない。
-}
noticeChecks :: [Notice] -> [TrustCheck]
noticeChecks = map \case
    BehindControl -> BehindControlFound
    ControlUnconfirmed -> ControlUnconfirmedFound
    AttestationSkipped -> AttestationSkippedFound
    AttestationFailed -> AttestationFailedFound
    EnvelopesUndelivered -> EnvelopesUndeliveredFound
    WitnessContradiction -> WitnessContradictionFound
    DiscardFailed -> DiscardFailedFound
    MergeFailed -> MergeFailedFound
    RecoveryChoiceUnconfirmed -> RecoveryChoiceUnconfirmedFound
    RecoveryDiverged -> RecoveryDivergedFound
    StorageNotice warning -> case warning of
        ErasureUnfinished _ -> StorageNoticeFound ErasureUnfinishedNotice 0
        ErasureUnchecked count -> StorageNoticeFound ErasureUncheckedNotice count
        ErasureWithheld withheld -> StorageNoticeFound ErasureWithheldNotice (length withheld)
        PackingUnfinished _ -> StorageNoticeFound PackingUnfinishedNotice 0
        AsideUnwritten _ -> StorageNoticeFound AsideUnwrittenNotice 0
        LabelUnwritten _ -> StorageNoticeFound LabelUnwrittenNotice 0
        DiscardsUnread -> StorageNoticeFound DiscardsUnreadNotice 0
        DiscardingUnfinished _ -> StorageNoticeFound DiscardingUnfinishedNotice 0
        LeftUnsettled _ -> StorageNoticeFound LeftUnsettledNotice 0
        CopiesUnwritten _ -> StorageNoticeFound CopiesUnwrittenNotice 0
        CopiesUnused _ -> StorageNoticeFound CopiesUnusedNotice 0
        Strays strays -> StorageNoticeFound StraysNotice (length strays)


-- | 鍵が届いて再判定されたら、待ちが解けた鍵の名前も消える。
missingRecordKeyNames :: OpenLineage -> [Text]
missingRecordKeyNames = keyNames . lackedKeys


keyNames :: Set.Set Eyrie.KeyName -> [Text]
keyNames = map (Utf8.decodeUtf8 . convertToBase Base16 . Eyrie.keyNameBytes) . Set.toAscList
