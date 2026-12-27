-- | 持っているオブジェクトの一覧と、端末ごとの Manifest のやり取り。
module Infrastructure.Sync.Store.Inventory
    ( syncInventory
    , syncObjectBytes
    , oversizedObjects
    , ownManifestBytes
    , receiveManifest
    , heldManifestBytes
    , manifestReply
    , receiveManifestReply
    , recallManifest
    , memberValid
    )
where

import Control.Exception (IOException, try)
import Control.Monad (mfilter, unless, void)
import Control.Monad.Except (ExceptT (..), runExceptT)
import Control.Monad.IO.Class (liftIO)
import Data.ByteString (ByteString)
import Data.Either (rights)
import Data.Foldable (fold, for_)
import Data.List (sort)
import Data.Maybe (isJust)
import Data.UUID.Types (UUID)
import Data.Word (Word64)
import System.Directory (doesDirectoryExist, doesFileExist, getFileSize, listDirectory)
import System.FilePath (dropExtension, takeExtension, takeFileName)

import Data.ByteString qualified as BS
import Data.ByteString.Builder qualified as Builder
import Data.ByteString.Lazy qualified as LBS
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.UUID.Types qualified as UUID

import Domain.Book
import Domain.Membership (membershipOrganization, validAt)
import Domain.Shared.Epoch (Epoch (..))
import Domain.Shared.Id (Id (..))
import Infrastructure.Crypto.KeyStore (KeyStore)
import Infrastructure.Store.Layout (StoreError (..), guarded, readStrict, withLock, writeDurably)
import Infrastructure.Store.Manifest
    ( Checkpoint (..)
    , Manifest (..)
    , manifestPath
    , readManifestBytes
    , saveCheckpoint
    , saveSeen
    )
import Infrastructure.Store.Object (maxObjectBytes, objectFiles, objectPath)
import Infrastructure.Store.Pack (packedBytes, packedIds, packedSizes)
import Infrastructure.Store.Tx (StoredBook (..), eraseReadyLocked, loadBook, storedManifestBytes)
import Infrastructure.Sync.Store.Quarantine


-- | Anti-Entropy の照合対象：正本・Attestation・Quarantine のオブジェクト ID（9.11.3）。
syncInventory :: FilePath -> IO [UUID]
syncInventory root = do
    objects <- objectFiles root
    -- ばらのファイルを先に見る（まとめる処理は、Pack を書いてからばらのファイルを消す）
    packed <- packedIds root
    attestations <- dirIds (attestationsDir root)
    quarantined <- map quarantinedObject <$> listQuarantine root
    pure
        ( sort
            (Set.toList (Set.fromList ([i | (Just i, _) <- objects] <> packed <> attestations <> quarantined)))
        )
    where
        dirIds dir = do
            exists <- doesDirectoryExist dir
            if not exists
                then pure []
                else do
                    files <- listDirectory dir
                    pure
                        [ objectId
                        | file <- files
                        , takeExtension file == ".owl"
                        , Just objectId <- [UUID.fromString (dropExtension (takeFileName file))]
                        ]


{- | 大きすぎて送れない正本のオブジェクト（@maxObjectBytes@ を超えるもの）。追記は作らせないが、上限を設ける前の記録には
ありうる。
-}
oversizedObjects :: FilePath -> IO [UUID]
oversizedObjects root = do
    loose <- objectFiles root >>= traverse (\(i, file) -> (i,) . fromIntegral <$> getFileSize file)
    packed <- packedSizes root
    pure [i | (i, size) <- [(i, size) | (Just i, size) <- loose] <> packed, size > maxObjectBytes]


-- | 転送のために暗号化オブジェクトのバイト列を読む（中身は解釈しない）。大きすぎて送れないものは、ないものとして答える。
syncObjectBytes :: FilePath -> UUID -> IO (Maybe ByteString)
syncObjectBytes root objectId = do
    let
        candidates = [objectPath root objectId, attestationPath root objectId]
    -- 読む間に Pack にまとめられてばらのファイルが消えたら、Pack から読む
    loose <- traverse (try @IOException . readStrict) candidates
    found <- case rights loose of
        bytes : _ -> pure (Just bytes)
        [] -> packedBytes root objectId
    pure (mfilter ((<= maxObjectBytes) . BS.length) found)


ownManifestBytes :: KeyStore -> FilePath -> UUID -> IO (Maybe (Word64, ByteString))
ownManifestBytes keys root peer = do
    loaded <- loadBook keys root peer
    case loaded of
        Right stored
            | Just _book <- storedBookId stored
            , Just (manifest, _) <- storedManifest stored
            , -- 読込が Manifest を読んだバイト列（読み直すと、その間の追記で seq と中身が食い違う）
              Just bytes <- storedManifestBytes stored ->
                pure (Just (manifestSeq manifest, bytes))
            | otherwise -> pure Nothing
        Left _ -> pure Nothing


{- | 他の端末の Manifest を受け取る。署名・Membership・巻き戻し（9.4.3）を確かめてから保存し、
受け入れた seq を記録する。同じ seq で内容が違うものは Equivocation として拒否する。
-}
receiveManifest
    :: KeyStore -> FilePath -> UUID -> UUID -> ByteString -> IO (Either StoreError Bool)
receiveManifest keys root peer from bytes = guarded $ withLock root peer do
    loaded <- loadBook keys root peer
    case loaded of
        Left e -> pure (Left e)
        Right stored -> case storedBookId stored of
            Nothing -> pure (Right False)
            Just book -> do
                -- 確かめ終えるまで、前に受け入れた Manifest を置き換えない
                previous <- heldManifestBytes root from
                checked <- readManifestBytes keys root book peer from bytes
                let
                    seen = storedSeen stored
                    known = Map.findWithDefault 0 from seen
                case checked of
                    Right (manifest, _)
                        | memberValid stored from (manifestEpoch manifest)
                        , manifestSeq manifest > known
                            || manifestSeq manifest == known && all (== bytes) previous -> do
                            writeDurably root True (manifestPath root from) (LBS.fromStrict bytes)
                            saveSeen root (Map.insert from (manifestSeq manifest) seen)
                            -- 相手が抹消の宣言を受け取った証拠なら、待っていた値を消せる（9.15.4）。消せなければ、次に開いたときに消す
                            void (try @IOException (eraseReadyLocked keys root peer stored))
                            pure (Right True)
                    _ -> pure (Right False)


-- | 前に受け入れた、他の端末の Manifest のバイト列。
heldManifestBytes :: FilePath -> UUID -> IO (Maybe ByteString)
heldManifestBytes root from = do
    held <- doesFileExist (manifestPath root from)
    if held then Just <$> readStrict (manifestPath root from) else pure Nothing


{- | Manifest を求めた端末（@requester@）への答え（9.4.3）：自端末の Manifest と、前に受け入れた相手の Manifest。
後者は、相手が帳簿のフォルダも資格情報ストアも巻き戻していたときに、相手が自分で気づくための証拠になる。
相手自身の署名を相手が確かめるので、送る側を信じる必要はない。どちらも Envelope のまま（hushway は中身を読めない）。

形式：自端末の Manifest の長さ（4 バイト、ビッグエンディアン）‖ 自端末の Manifest ‖ 相手の Manifest（なければ空）。
-}
manifestReply :: KeyStore -> FilePath -> UUID -> UUID -> IO (Maybe (Word64, ByteString))
manifestReply keys root peer requester =
    ownManifestBytes keys root peer >>= traverse \(number, own) -> do
        held <- if requester == peer then pure Nothing else heldManifestBytes root requester
        let
            size = LBS.toStrict (Builder.toLazyByteString (Builder.word32BE (fromIntegral (BS.length own))))
        pure (number, size <> own <> fold held)


{- | 'manifestReply' を受け取る：相手の Manifest は 'receiveManifest' で、自端末の Manifest は巻き戻しの証拠として確かめる。
相手の Manifest を受け入れたかを返す。長さが合わなければ何もしない。
-}
receiveManifestReply
    :: KeyStore -> FilePath -> UUID -> UUID -> ByteString -> IO (Either StoreError Bool)
receiveManifestReply keys root peer from reply
    | BS.length sizeBytes == 4 && BS.length rest >= size = runExceptT do
        unless (BS.null witness) (ExceptT (recallManifest keys root peer witness))
        ExceptT (receiveManifest keys root peer from theirs)
    | otherwise = pure (Right False)
    where
        (sizeBytes, rest) = BS.splitAt 4 reply
        size = BS.foldl' (\n b -> n * 256 + fromIntegral b) 0 sizeBytes
        (theirs, witness) = BS.splitAt size rest


{- | 他の端末が持っていた自端末の Manifest（@witness@）が、いまの正本の Manifest より新しいか、同じ番号で内容が違えば、
控えと番号の記録をそれに合わせる。次に開いたときに巻き戻しとして知らせ、次の番号はそれより大きくなる。
正本は変えない（失われた記録は、同期か復元で戻す）。自端末の署名がなければ使わない。
-}
recallManifest :: KeyStore -> FilePath -> UUID -> ByteString -> IO (Either StoreError ())
recallManifest keys root peer witness = guarded $ withLock root peer $ runExceptT do
    stored <- ExceptT (loadBook keys root peer)
    for_ (storedBookId stored) \book ->
        liftIO (readManifestBytes keys root book peer peer witness) >>= \case
            Right (recalled, hash)
                | manifestSeq recalled >= Map.findWithDefault 0 peer (storedSeen stored)
                , Just hash /= (snd <$> storedManifest stored) -> liftIO do
                    -- 番号の記録も変えるので、開いたままの帳簿からの追記も読み直して、この番号より大きい番号を使う
                    saveSeen root (Map.insert peer (manifestSeq recalled) (storedSeen stored))
                    void (saveCheckpoint keys book peer (Checkpoint (manifestSeq recalled) hash))
            _ -> pure ()


memberValid :: StoredBook -> UUID -> Epoch -> Bool
memberValid stored peer epoch =
    membershipOrganization (bookMembership (storedState stored)) == Nothing
        || isJust (validAt (Id peer) epoch (bookMembership (storedState stored)))
