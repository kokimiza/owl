{- | eyrie の記録を、開いた帳簿の器に入れる（packages/eyrie/docs/design/08-owl.md 8.3）。

記録は帳簿のフォルダの @record/@ に置く。仮想帳簿は正本とは別の記録として
@.owl/sandbox/<識別子>/record/@ に置き、正本の記録には書かない。
-}
module Infrastructure.OpenBook.Session.Lineage
    ( recordFolder
    , sandboxRecordFolder
    , deskFor
    , lineageIn
    , storeErrorOf
    , noticeChecks
    )
where

import Data.UUID.Types (UUID)
import Eyrie (Warning (..), localStore)
import System.Directory (doesDirectoryExist)
import System.FilePath ((</>))

import Domain.Book (BookId)
import Domain.Book.State (withOriginalErasure)
import Domain.Management.Tags (SandboxId)
import Domain.OriginalErasure
    ( unconfirmOriginalErasure
    , unconfirmedOriginalErasure
    )
import Domain.Shared.Id (Id (..))
import Infrastructure.Crypto.KeyStore (KeyStore)
import Infrastructure.Lineage.Chronicle (Chronicle (..))
import Infrastructure.Lineage.KeyRing (Desk (..))
import Infrastructure.Lineage.OriginalErasure (checkErasureCheckpoint, loadOriginalErasure)
import Infrastructure.Lineage.Recording
    ( Notice (..)
    , OpenLineage
    , Trouble (..)
    , noticed
    , noticesOf
    , openLineage
    , readBook
    )
import Infrastructure.Store.Identity (identityFile, loadIdentity, loadIdentityOrganization)
import Infrastructure.Store.Layout.Failure (StoreError (..), StoreReason (..))
import Query.NetworkPulse (StorageNoticeKind (..), TrustCheck (..))


-- | 正本の記録の置き場。
recordFolder :: FilePath -> FilePath
recordFolder root = root </> "record"


-- | 仮想帳簿の記録の置き場。正本とは別の記録にする。
sandboxRecordFolder :: FilePath -> SandboxId -> FilePath
sandboxRecordFolder root (Id sandbox) = root </> ".owl" </> "sandbox" </> show sandbox </> "record"


deskFor :: KeyStore -> UUID -> BookId -> Desk
deskFor keys peer book = Desk book (Id peer) keys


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
lineageIn keys peer root storedPresent = do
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
            lineage <- openLineage org desk store
            case lineage of
                Left trouble -> pure (Left (storeErrorOf root trouble))
                Right held ->
                    readBook desk held >>= \case
                        Left trouble -> pure (Left (storeErrorOf root trouble))
                        Right chronicle ->
                            loadOriginalErasure store desk held chronicle >>= \case
                                Right erasures ->
                                    checkErasureCheckpoint desk chronicle erasures >>= \case
                                        Right verified ->
                                            let
                                                restored = chronicle {chronicled = withOriginalErasure verified (chronicled chronicle)}
                                            in
                                                pure (Right (Just (held, restored, noticesOf held)))
                                        Left _ ->
                                            let
                                                warned = noticed [StorageNotice (ErasureUnchecked 1)] held
                                                restored =
                                                    chronicle {
                                                        chronicled =
                                                            withOriginalErasure (unconfirmOriginalErasure erasures) (chronicled chronicle)
                                                        }
                                            in
                                                pure (Right (Just (warned, restored, noticesOf warned)))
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
    NotOpened _ -> Unreadable (recordFolder root) "記録を開けません"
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
