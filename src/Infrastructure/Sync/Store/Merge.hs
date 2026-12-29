-- | 分岐の統合 Tx と、その署名の書込（9.11.7）。
module Infrastructure.Sync.Store.Merge
    ( mergeIfPossible
    , mergeInTurn
    , mergeLocked
    , appendMerge
    , writeAttestation
    , attestationFor
    , updateManifestAfterMerge
    )
where

import Control.Monad (forM, void)
import Control.Monad.Except (runExceptT)
import Data.Aeson (Value)
import Data.Either (isRight)
import Data.Maybe (mapMaybe)
import Data.Time.Clock (getCurrentTime)
import Data.UUID.Types (UUID)
import Eyrie (localStore, mergeHeads, position, result)
import System.Directory (doesDirectoryExist)

import Data.ByteString.Lazy qualified as LBS
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Domain.Book
import Domain.Book.Merge (MergeError (..), Merged (..), mergeBranches, quietRoundsFor)
import Domain.Book.Merge.Identity (mergeEpoch, mergePeer)
import Domain.Shared.Digest (TxDigest, sha256)
import Domain.Shared.Id (Id (..), Kind (KTx))
import Infrastructure.Codec (canonicalJson, encodeTxBody)
import Infrastructure.Codec.Redactable (plainBody)
import Infrastructure.Crypto.KeyStore (KeyStore)
import Infrastructure.IdGen (generateId, newIdSupply)
import Infrastructure.Lineage.Attesting (registered)
import Infrastructure.Lineage.Chronicle (Chronicle (..))
import Infrastructure.Lineage.Exchange (settling)
import Infrastructure.Lineage.Trouble (Notice, OpenLineage (..), noticesOf)
import Infrastructure.Membership (signingEpoch)
import Infrastructure.OpenBook.Session.Lineage (deskFor, lineageIn, recordFolder)
import Infrastructure.Store.Identity (loadIdentity)
import Infrastructure.Store.Layout (StoreError (..), guarded, withLock, writeDurably)
import Infrastructure.Store.Manifest (Manifest (..), commitManifest, sealManifest)
import Infrastructure.Store.MergeAttestation
    ( MergeAttestation (..)
    , decodeMergeAttestation
    , encodeMergeAttestation
    )
import Infrastructure.Store.Object (decodeObject, encodeObject, objectPath)
import Infrastructure.Store.Tx
    ( LoadReport (..)
    , StoredBook (..)
    , StoredTx (..)
    , loadBook
    , storedHistory
    , storedTips
    )
import Infrastructure.Sync.Store.Inventory
import Infrastructure.Sync.Store.Promote
import Infrastructure.Sync.Store.Quarantine


-- * 統合・競合・解決


{- | 分岐していれば統合を試みる。競合があれば理由を返し、分岐のままにする。

記録を一つ受け取るたびには行わない。端末ごとに違う途中の組み合わせを統合すると、別々の統合 Tx ができ、
それをまた互いに統合し合う。すべての末端がそろってから行えば、どの端末でも同じ一つの統合 Tx になる（9.3.3）。
-}
mergeIfPossible
    :: KeyStore -> FilePath -> UUID -> IO (Either StoreError (Maybe MergeError, [Notice]))
mergeIfPossible keys root peer = do
    recorded <- doesDirectoryExist (recordFolder root)
    if recorded
        then guarded $ withLock root peer (mergeRecord keys root peer)
        else guarded $ withLock root peer (Right . (,[]) <$> mergeLocked keys root peer)


-- | 記録のある帳簿の統合。先端が一つなら何もしない。合わない先端は分岐のままにする。
mergeRecord :: KeyStore -> FilePath -> UUID -> IO (Either StoreError (Maybe MergeError, [Notice]))
mergeRecord keys root peer =
    lineageIn keys peer root False >>= \case
        Left err -> pure (Left err)
        Right Nothing -> pure (Right (Nothing, []))
        Right (Just (OpenLineage r _, _, _))
            | Set.size (position r) <= 1 -> pure (Right (Nothing, []))
            | otherwise -> do
                runExceptT (registered r (Id peer)) >>= \case
                    Left _ -> pure (Right (Nothing, []))
                    Right me ->
                        mergeHeads r me >>= \case
                            Left _ -> pure (Right (Nothing, []))
                            Right merged -> do
                                identity <- loadIdentity root
                                case identity of
                                    Right (Just book) -> do
                                        settled <-
                                            settling
                                                (deskFor keys peer book)
                                                (localStore (recordFolder root))
                                                (OpenLineage (result merged) [])
                                        pure (Right (Nothing, noticesOf settled))
                                    _ -> pure (Right (Nothing, []))


{- | 受信が落ち着いたとき（正本が @quiet@ 巡の間変わらない）に、自分の順番なら統合する（9.11.7）。
統合したか、競合で統合できないか、することがなければ 'True'。順番を待つ・保存できなかったなら 'False'（次の巡で試す）。

端末が一斉に統合すると、見えている末端が少しでも違えば別々の統合 Tx ができ、それをまた一斉に統合し合って終わらない。
順番をずらせば、先の端末の統合が届き、後の端末は統合せずに済む。先の端末がいなければ、次の端末が引き継ぐ。
-}
mergeInTurn :: KeyStore -> FilePath -> UUID -> Int -> IO Bool
mergeInTurn keys root peer quiet = do
    recorded <- doesDirectoryExist (recordFolder root)
    if recorded then mergeRecordInTurn keys root peer quiet else mergeStoredInTurn keys root peer quiet


mergeRecordInTurn :: KeyStore -> FilePath -> UUID -> Int -> IO Bool
mergeRecordInTurn keys root peer quiet =
    lineageIn keys peer root False >>= \case
        Right (Just (OpenLineage r _, chronicle, _))
            | Set.size (position r) <= 1 -> pure True
            | quiet >= quietRoundsFor (Id peer) (bookMembership (chronicled chronicle)) ->
                either (const False) (const True) <$> mergeIfPossible keys root peer
            | otherwise -> pure False
        _ -> pure False


mergeStoredInTurn :: KeyStore -> FilePath -> UUID -> Int -> IO Bool
mergeStoredInTurn keys root peer quiet = do
    loaded <- loadBook keys root peer
    case loaded of
        Right stored
            -- 正本へ移す途中（オブジェクトを書いた後、Manifest の前）で止まっていた。相手はこの端末が持っていると見るので、
            -- 送り直されない。Quarantine に残っているものから続きを行う
            | not (null (reportUnreachable (storedReport stored))) ->
                promoteQuarantine keys root peer >>= \case
                    Right resumed | promotedCount resumed > 0 -> pure False
                    _ -> settle stored
            | otherwise -> settle stored
        Left _ -> pure False
    where
        settle stored
            | not (maybe False isDiverged (storedLineage stored)) = pure True
            | quiet >= quietRoundsFor (Id peer) (bookMembership (storedState stored)) =
                isRight <$> mergeIfPossible keys root peer
            | otherwise = pure False


mergeLocked :: KeyStore -> FilePath -> UUID -> IO (Maybe MergeError)
mergeLocked keys root peer = do
    loaded <- loadBook keys root peer
    case loaded of
        Left _ -> pure Nothing
        Right stored
            | not (maybe False isDiverged (storedLineage stored)) -> pure Nothing
            | otherwise -> case storedTips stored of
                [] -> pure Nothing
                local : _ -> do
                    let
                        digests = Map.map stxDigest (storedTxs stored)
                    case mergeBranches local digests (storedHistory stored) of
                        Left reason -> pure (Just reason)
                        Right merged -> do
                            appendMerge keys root peer stored merged
                            pure Nothing


appendMerge :: KeyStore -> FilePath -> UUID -> StoredBook -> Merged -> IO ()
appendMerge keys root peer stored merged = do
    case storedBookId stored of
        Nothing -> pure ()
        Just book -> do
            let
                header = mergedTx merged
                digestOf t = stxDigest <$> Map.lookup t (storedTxs stored)
                Id mergeAuthor = mergePeer
            case encodeTxBody digestOf mergeAuthor mergeEpoch header [] of
                Left _ -> pure ()
                Right body -> do
                    let
                        Id objectId = txId header
                    sealed <- encodeObject keys peer objectId book "Tx" (plainBody body)
                    case sealed of
                        Left _ -> pure ()
                        Right bytes -> do
                            writeDurably root False (objectPath root objectId) bytes
                            writeAttestation keys root peer book stored header (sha256 (LBS.toStrict (canonicalJson body)))
                            updateManifestAfterMerge keys root peer book stored header body


writeAttestation
    :: KeyStore -> FilePath -> UUID -> BookId -> StoredBook -> TxHeader -> TxDigest -> IO ()
writeAttestation keys root peer book stored header digest = do
    Id objectId <- generateId
    now <- getCurrentTime
    epoch <- signingEpoch keys root peer book (bookMembership (storedState stored))
    let
        body =
            encodeMergeAttestation
                MergeAttestation {
                    attestedBook = book
                    , attestingPeer = peer
                    , attestingEpoch = epoch
                    , attestedMerge = txId header
                    , attestedDigest = digest
                    , attestedAt = now
                    }
    sealed <- encodeObject keys peer objectId book "Attestation" (plainBody body)
    case sealed of
        Right bytes -> writeDurably root False (attestationPath root objectId) bytes
        Left _ -> pure ()


-- | 統合 Tx の、正本にある内容を確かめた端末（統合 Tx の ID で引く）。違う内容への記録は数えない。
attestationFor :: KeyStore -> FilePath -> UUID -> Id 'KTx -> IO [UUID]
attestationFor keys root peer mergeTx = do
    loaded <- loadBook keys root peer
    case loaded of
        Right stored
            | Just book <- storedBookId stored -> do
                ids <- syncInventory root
                bodies <- forM ids \objectId -> do
                    bytes <- syncObjectBytes root objectId
                    case bytes of
                        Nothing -> pure Nothing
                        Just raw -> do
                            decoded <- decodeObject keys peer book (Just objectId) raw
                            pure case decoded of
                                Right ("Attestation", body)
                                    | Right a <- decodeMergeAttestation body
                                    , attestedMerge a == mergeTx
                                    , all ((== attestedDigest a) . stxDigest) (Map.lookup mergeTx (storedTxs stored)) ->
                                        Just (attestingPeer a)
                                _ -> Nothing
                pure (mapMaybe id bodies)
        _ -> pure []


updateManifestAfterMerge
    :: KeyStore -> FilePath -> UUID -> BookId -> StoredBook -> TxHeader -> Value -> IO ()
updateManifestAfterMerge keys root peer book stored header body = do
    now <- getCurrentTime
    ids <- newIdSupply
    epoch <- signingEpoch keys root peer book (bookMembership (storedState stored))
    let
        digest = sha256 (LBS.toStrict (canonicalJson body))
        before = maybe 0 (manifestSeq . fst) (storedManifest stored)
        next = max before (Map.findWithDefault 0 peer (storedSeen stored)) + 1
        manifest =
            Manifest
                peer
                epoch
                next
                (snd <$> storedManifest stored)
                (Map.singleton (txId header) digest)
                (Map.size (storedTxs stored) + 1)
                now
    sealed <- sealManifest keys book (ids 0) manifest >>= either fail pure
    void (commitManifest keys root book (Map.insert peer next (storedSeen stored)) manifest sealed)
