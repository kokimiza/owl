{- | 仮想帳簿の保存（設計書 6.24.8・9.1）。

置き場は端末ローカル領域の @.owl/sandbox/<仮想帳簿の ID>/@ で、正本と同じ形式の保存オブジェクト（署名付き・暗号化済み）を
置く。@store/@・Manifest・同期・バックアップには入れない（MG16）。オブジェクトの種類は @Sandbox@（名前と起点）と
@SandboxTx@（Tx。body の形は正本の Tx と同じ）で、正本の @Tx@ とは分ける。@store/@ に写しても、正本の Tx として読まれない。

使っている仮想帳簿の ID だけを @.owl/sandbox/current@ に平文で置く。
-}
module Infrastructure.Store.Sandbox
    ( StoredSandbox (..)
    , loadSandboxIds
    , loadSandbox
    , appendSandbox
    , appendSandboxTx
    , discardSandbox
    , loadSelection
    , saveSelection
    , clearSelection
    )
where

import Control.Monad (foldM, unless, when)
import Control.Monad.Except (ExceptT (..), liftEither, runExceptT, throwError, withExceptT)
import Control.Monad.IO.Class (liftIO)
import Data.Aeson (object, (.:), (.=))
import Data.Aeson.Types (parseEither)
import Data.Bifunctor (first)
import Data.List (sort)
import Data.Map.Strict (Map)
import Data.Maybe (isNothing, mapMaybe)
import Data.Traversable (for)
import Data.UUID.Types (UUID)
import System.Directory
    ( createDirectoryIfMissing
    , doesDirectoryExist
    , doesFileExist
    , listDirectory
    , removeDirectoryRecursive
    , removeFile
    )
import System.FilePath (dropExtension, takeExtension, (</>))

import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.UUID.Types qualified as UUID

import Domain.Book (BookId, TxHeader (..), TxLink (..))
import Domain.Event (DomainEvent)
import Domain.Management.Tags (SandboxId)
import Domain.Sandbox
import Domain.Shared.Digest (TxDigest, sha256)
import Domain.Shared.Epoch (Epoch)
import Domain.Shared.Id (Id (..), Kind (KTx))
import Infrastructure.Codec
    ( Stored (..)
    , TxBody (..)
    , canonicalJson
    , decodeTxBody
    , encodeTxBody
    , exactRecord
    , version
    )
import Infrastructure.Codec.Redactable (SaltSeed, SealedBody (..), plainBody, sealBody)
import Infrastructure.Crypto.KeyStore (KeyStore)
import Infrastructure.Store.Layout
import Infrastructure.Store.Layout.Path (tmpDir)
import Infrastructure.Store.Object
    ( VerifiedObject
    , sealVerified
    , verifiedBody
    , verifiedBodyBytes
    , verifiedKind
    , verifyObject
    )


-- | 読み込んだ仮想帳簿と、その Tx の 'TxDigest'。
data StoredSandbox = StoredSandbox {
    storedSandbox :: SandboxBook
    , storedSandboxDigests :: Map (Id 'KTx) TxDigest
    }
    deriving stock (Eq, Show)


folderOf :: FilePath -> SandboxId -> FilePath
folderOf root (Id i) = sandboxesDir root </> UUID.toString i


-- | 仮想帳簿の中のオブジェクト。名前は、仮想帳簿の ID（名前と起点）か Tx の ID。
objectIn :: FilePath -> SandboxId -> UUID -> FilePath
objectIn root i name = folderOf root i </> (UUID.toString name <> ".owl")


selectionFile :: FilePath -> FilePath
selectionFile root = sandboxesDir root </> "current"


-- | この端末にある仮想帳簿の ID。
loadSandboxIds :: FilePath -> IO (Either StoreError [SandboxId])
loadSandboxIds root = guarded do
    exists <- doesDirectoryExist (sandboxesDir root)
    names <- if exists then listDirectory (sandboxesDir root) else pure []
    pure (Right (sort (map Id (mapMaybe UUID.fromString names))))


{- | 仮想帳簿を読み込む。署名・種類・帳簿・親の 'TxDigest' を確かめ、起点から途切れずに続くものだけを受け付ける。
@digestOf@ は正本の Tx の 'TxDigest'。
-}
loadSandbox
    :: KeyStore
    -> FilePath
    -> UUID
    -> BookId
    -> (Id 'KTx -> Maybe TxDigest)
    -> SandboxId
    -> IO (Either StoreError StoredSandbox)
loadSandbox keys root peer book digestOf i@(Id own) = guarded $ runExceptT do
    present <- liftIO (doesFileExist described)
    unless present (throwError (SandboxMissing i))
    names <- liftIO (objectNames root i)
    blank <- readable described . sandboxOf =<< opened own
    -- 起点が正本にない（別の時点のバックアップから復元したなど）なら、何を起点に試算したのか示せない
    when
        (isNothing (digestOf (sandboxBase blank)))
        (throwError (Unreadable described "the base Tx is not in the book"))
    txs <- for (filter (/= own) names) \name -> do
        v <- opened name
        body <- readable (objectIn root i name) (txOf name v)
        pure (body, sha256 (verifiedBodyBytes v))
    chained blank txs
    where
        described = objectIn root i own
        readable file = liftEither . first (Unreadable file)
        opened name = do
            let
                file = objectIn root i name
            bytes <- liftIO (readStrict file)
            withExceptT (unreadableObject file) (ExceptT (verifyObject keys peer book (Just name) bytes))
        ofKind kind v =
            unless
                (verifiedKind v == kind)
                (Left ("not " <> T.unpack kind <> ": " <> T.unpack (verifiedKind v)))
        sandboxOf :: VerifiedObject -> Either String SandboxBook
        sandboxOf v = do
            ofKind sandboxKind v
            (itself, name, base, createdAt) <- parseEither description (verifiedBody v)
            unless (itself == i) (Left "another sandbox")
            first show (createSandbox i name base createdAt)
        description = exactRecord "Sandbox" ["format", "peer", "epoch", "sandbox", "name", "base", "createdAt"] \o -> do
            version "仮想帳簿の形式" sandboxFormat =<< o .: "format"
            (,,,)
                <$> (o .: "sandbox" >>= fromStored)
                <*> o .: "name"
                <*> (o .: "base" >>= fromStored)
                <*> (o .: "createdAt" >>= fromStored)
        txOf :: UUID -> VerifiedObject -> Either String TxBody
        txOf name v = do
            ofKind sandboxTxKind v
            body <- decodeTxBody (verifiedBody v)
            unless (txId (bodyHeader body) == Id name && txBook (bodyHeader body) == book) (Left "another Tx")
            Right body
        -- 起点に続く Tx から順につなぐ。つながらないものが残れば、欠けたか差し替えられたものとして断る
        chained blank txs = do
            let
                next = Map.fromList [(parent, tx) | tx@(body, _) <- txs, Follows parent <- [txLink (bodyHeader body)]]
                follow from = case Map.lookup from next of
                    Just tx@(body, _) -> tx : follow (txId (bodyHeader body))
                    Nothing -> []
                -- 同じ ID の Tx は二つないので、起点から二度同じものに着くことはない
                ordered = take (length txs) (follow (sandboxBase blank))
            when
                (length ordered /= length txs)
                (throwError (Unreadable (folderOf root i) "Tx not connected to the base"))
            liftEither (foldM continue (StoredSandbox blank Map.empty) ordered)
        continue stored (body, digest) = first (Unreadable (objectIn root i (uuidOf (txId (bodyHeader body))))) do
            let
                sandbox = storedSandbox stored
                parent = sandboxHead sandbox
                known = maybe (digestOf parent) Just (Map.lookup parent (storedSandboxDigests stored))
            unless (Map.lookup parent (bodyParents body) == known) (Left "another parent Tx")
            recorded <- first show (recordInSandbox (bodyHeader body) (bodyEvents body) sandbox)
            Right
                (StoredSandbox recorded (Map.insert (txId (bodyHeader body)) digest (storedSandboxDigests stored)))


uuidOf :: Id k -> UUID
uuidOf (Id u) = u


sandboxKind, sandboxTxKind :: T.Text
sandboxKind = "Sandbox"
sandboxTxKind = "SandboxTx"


sandboxFormat :: Int
sandboxFormat = 1


-- | 仮想帳簿の中のオブジェクトの名前。@.owl@ で終わるのに ID でないものは、読めないものとして断る。
objectNames :: FilePath -> SandboxId -> IO [UUID]
objectNames root i = do
    names <- filter ((== ".owl") . takeExtension) <$> listDirectory (folderOf root i)
    for names \name ->
        maybe
            (ioError (userError ("not an object name: " <> name)))
            pure
            (UUID.fromString (dropExtension name))


-- | 新しい仮想帳簿を置く（Tx はまだない）。
appendSandbox
    :: KeyStore -> FilePath -> UUID -> Epoch -> BookId -> SandboxBook -> IO (Either StoreError ())
appendSandbox keys root peer epoch book sandbox = guarded $ withLock root peer $ runExceptT do
    let
        i@(Id own) = sandboxId sandbox
        body =
            object
                [ "format" .= sandboxFormat
                , -- 署名した端末と Epoch（どの保存オブジェクトの body にもあり、鍵を選ぶのに使う）
                  "peer" .= toStored peer
                , "epoch" .= toStored epoch
                , "sandbox" .= toStored i
                , "name" .= sandboxName sandbox
                , "base" .= toStored (sandboxBase sandbox)
                , "createdAt" .= toStored (sandboxCreatedAt sandbox)
                ]
    sealed <- sealing (sealVerified keys peer own book sandboxKind (plainBody body))
    liftIO (writeDurably root False (objectIn root i own) sealed)


sealing :: IO (Either String a) -> ExceptT StoreError IO a
sealing = withExceptT (StoreFailed . detailReason) . ExceptT


{- | 仮想帳簿に Tx を一つ追記し、その 'TxDigest' を返す。@sandbox@ は判断に使った（追記する前の）仮想帳簿。
ほかのプロセスが先に追記していれば 'Stale'、破棄されていれば 'SandboxMissing' とする。
-}
appendSandboxTx
    :: KeyStore
    -> SaltSeed
    -> FilePath
    -> UUID
    -> (Id 'KTx -> Maybe TxDigest)
    -> Epoch
    -> SandboxBook
    -> TxHeader
    -> [DomainEvent]
    -> IO (Either StoreError TxDigest)
appendSandboxTx keys seed root peer digestOf epoch sandbox header events = guarded $ withLock root peer $ runExceptT do
    present <- liftIO (doesFileExist (objectIn root i own))
    unless present (throwError (SandboxMissing i))
    names <- liftIO (objectNames root i)
    let
        judged = own : [uuidOf (txId h) | (h, _) <- sandboxTxs sandbox]
    when (sort names /= sort judged) $
        throwError (Stale [sandboxHead sandbox] [Id name | name <- names, name `notElem` judged])
    body <-
        liftEither . first (\missing -> Stale [sandboxHead sandbox] [missing]) $
            sealBody seed <$> encodeTxBody digestOf peer epoch header events
    sealed <- sealing (sealVerified keys peer (uuidOf (txId header)) (txBook header) sandboxTxKind body)
    liftIO (writeDurably root False (objectIn root i (uuidOf (txId header))) sealed)
    pure (sha256 (LBS.toStrict (canonicalJson (signedBody body))))
    where
        i@(Id own) = sandboxId sandbox


{- | 仮想帳簿を破棄する。使っているものなら、先に正本へ戻す。フォルダの名前を変えてから消すので、途中で止まっても
仮想帳簿としては残らない（@.owl/tmp/@ に残ったものは、中断した書込の一時ファイルと同じに知らせる）。
-}
discardSandbox :: FilePath -> UUID -> SandboxId -> IO (Either StoreError ())
discardSandbox root peer i = guarded $ withLock root peer $ runExceptT do
    present <- liftIO (doesDirectoryExist (folderOf root i))
    unless present (throwError (SandboxMissing i))
    selected <- ExceptT (loadSelection root)
    when (selected == Just i) (ExceptT (clearSelection root))
    liftIO do
        createDirectoryIfMissing True (tmpDir root)
        renameDirectoryDurably (folderOf root i) leaving
        removeDirectoryRecursive leaving
    where
        leaving = tmpDir root </> ("sandbox-" <> UUID.toString (uuidOf i))


-- | 使っている仮想帳簿。なければ正本を使っている。読めなければ、正本とみなさずに断る。
loadSelection :: FilePath -> IO (Either StoreError (Maybe SandboxId))
loadSelection root = guarded do
    chosen <- doesFileExist (selectionFile root)
    if not chosen
        then pure (Right Nothing)
        else do
            bytes <- BS.readFile (selectionFile root)
            pure
                ( maybe
                    (Left (Unreadable (selectionFile root) "not a sandbox ID"))
                    (Right . Just . Id)
                    (either (const Nothing) (UUID.fromText . T.strip) (TE.decodeUtf8' bytes))
                )


saveSelection :: FilePath -> SandboxId -> IO (Either StoreError ())
saveSelection root (Id i) =
    guarded
        (Right <$> writeDurably root True (selectionFile root) (LBS.fromStrict (UUID.toASCIIBytes i)))


-- | 正本に戻す。
clearSelection :: FilePath -> IO (Either StoreError ())
clearSelection root = guarded do
    chosen <- doesFileExist (selectionFile root)
    when chosen (removeFile (selectionFile root))
    pure (Right ())
