-- | オブジェクトの配置と署名・暗号化した Envelope（9.2）。
module Infrastructure.Store.Object
    ( objectPath
    , objectCandidates
    , objectFiles
    , encodeObject
    , sealVerified
    , VerifiedObject
    , verifiedKind
    , verifiedBody
    , verifiedBodyBytes
    , verifiedSigned
    , verifiedSlots
    , verifiedErased
    , verifiedAttestation
    , Attestation
    , attestedFile
    , verifyObject
    , decodeObject
    , decodeKnownObject
    , withoutValues
    , currentKeyVersion
    , awaitsRenewedKey
    )
where

import Control.Monad (filterM)
import Crypto.Error (CryptoFailable (..))
import Data.Aeson (Value)
import Data.Bifunctor (bimap, first)
import Data.ByteArray (ScrubbedBytes)
import Data.ByteString (ByteString)
import Data.Maybe (isNothing)
import Data.Set (Set)
import Data.Text (Text)
import Data.Traversable (for)
import Data.UUID.Types (UUID)
import Data.Word (Word32)
import System.Directory (doesDirectoryExist, doesFileExist, listDirectory)
import System.FilePath (dropExtension, takeExtension, (</>))

import Crypto.PubKey.Ed25519 qualified as Ed
import Data.ByteString.Lazy qualified as LBS
import Data.UUID.Types qualified as UUID

import Domain.Book (BookId)
import Domain.Shared.Digest (ObjectHash, sha256)
import Domain.Shared.Id (Id (..))
import Infrastructure.Codec.Redactable
    ( FilledBody (..)
    , SealedBody (..)
    , eraseValues
    , fillBody
    )
import Infrastructure.Crypto.KeyStore
import Infrastructure.Crypto.ObjectFailure (ObjectFailure (..), describeFailure)
import Infrastructure.Store.Attestation (Attestation (..))
import Infrastructure.Store.Layout (objectsDir)

import Infrastructure.Crypto.Envelope qualified as Envelope


-- | @store/objects/<先頭2文字>/<object-id>.owl@
objectPath :: FilePath -> UUID -> FilePath
objectPath root objectId = objectsDir root </> take 2 name </> (name <> ".owl")
    where
        name = UUID.toString objectId


{- | オブジェクトの候補：@store/objects/@ の下の @.owl@ の名前（ID の順。順序の根拠には使わない）。
名前が ID でないものは 'Nothing' で返す（壊れたものとして報告する）。

名前だけで選び、ファイルごとに属性を問い合わせない（Windows では 1 件ごとの負担が大きい。設計書 12.4）。
そのため @.owl@ の名前のフォルダも含む。これを使うのは、候補をすべて読み、ファイルとして読めないものを
壊れたオブジェクトとして扱う読込（'Infrastructure.Store.Tx.loadBook'）だけにする。中身を読まずに
「持っている」とみなす使い方（同期の目録など）は 'objectFiles' を使う。
-}
objectCandidates :: FilePath -> IO [(Maybe UUID, FilePath)]
objectCandidates root = do
    exists <- doesDirectoryExist (objectsDir root)
    if not exists
        then pure []
        else do
            shards <- map (objectsDir root </>) <$> listDirectory (objectsDir root)
            dirs <- filterM doesDirectoryExist shards
            concat <$> for dirs \dir -> do
                names <- listDirectory dir
                pure
                    [(UUID.fromString (dropExtension name), dir </> name) | name <- names, takeExtension name == ".owl"]


-- | オブジェクトのファイル：候補（'objectCandidates'）のうち、通常のファイルであるもの。
objectFiles :: FilePath -> IO [(Maybe UUID, FilePath)]
objectFiles root = objectCandidates root >>= filterM (doesFileExist . snd)


{- | この端末が持つ DEK の最新版。版は 1 から欠けなく登録されている前提で、登録の有無を順に確かめる。
鍵の更新（9.8.4）の後は新しい版が返り、以後のオブジェクトはその版で暗号化される。古い版も残るので
古いオブジェクトはそのまま読める。
-}
currentKeyVersion :: KeyStore -> UUID -> UUID -> IO (Either String Word32)
currentKeyVersion keys repository peer = go 1
    where
        go v
            | v > 10000 = pure (Left "鍵の版が多すぎる")
            | otherwise =
                readKey keys repository peer (DataKey v) >>= \case
                    Left _ -> pure (Left (describeFailure KeyStoreUnreadable))
                    Right Nothing
                        | v == 1 -> pure (Left (describeFailure KeyNotHeld))
                        | otherwise -> pure (Right (v - 1))
                    Right (Just _) -> go (v + 1)


{- | 帳簿に記録済みの鍵の版（@recorded@）を、この端末がまだ持っていないか。鍵の更新の記録だけが先に届いた間に当たる。
この間は会計の記録を書かない。古い版で暗号化すると、失効した端末が読めてしまう（CR4）。
-}
awaitsRenewedKey :: KeyStore -> UUID -> UUID -> Word32 -> IO Bool
awaitsRenewedKey keys repository peer recorded
    | recorded <= 1 = pure False
    | otherwise = either (const False) isNothing <$> readKey keys repository peer (DataKey recorded)


-- | 鍵の不足や認証の失敗を保存前に返す。暗号化には DEK の最新版を使う。
encodeObject
    :: KeyStore -> UUID -> UUID -> BookId -> Text -> SealedBody -> IO (Either String LBS.ByteString)
encodeObject keys peer objectId (Id repository) kind body = do
    version <- currentKeyVersion keys repository peer
    case version of
        Left e -> pure (Left e)
        Right v -> do
            dek <- required keys repository peer (DataKey v)
            signing <- required keys repository peer SigningKey
            case (,) <$> dek <*> signing of
                Left e -> pure (Left (describeFailure e))
                Right (key, seed) -> case Ed.secretKey seed of
                    CryptoFailed _ -> pure (Left "署名鍵が不正")
                    CryptoPassed secret ->
                        fmap LBS.fromStrict
                            <$> Envelope.encryptObject
                                (Envelope.Header objectId repository v)
                                key
                                secret
                                kind
                                (signedBody body)
                                (sealedValues body)


{- | 封をした保存オブジェクトを、この端末自身が読み戻せることまで確かめる。読み戻せなければ書かない
（例：参加したばかりの端末が、複製が自分の登録に追いつく前の Epoch で署名すると、自分の帳簿が読めなくなる。9.10.3）。
-}
sealVerified
    :: KeyStore -> UUID -> UUID -> BookId -> Text -> SealedBody -> IO (Either String LBS.ByteString)
sealVerified keys peer objectId book kind body = do
    sealed <- encodeObject keys peer objectId book kind body
    case sealed of
        Left e -> pure (Left e)
        Right bytes -> do
            readBack <- verifyObject keys peer book (Just objectId) (LBS.toStrict bytes)
            pure case readBack of
                Left reason -> Left ("この端末が検証できない署名になる：" <> describeFailure reason)
                Right _ -> Right bytes


{- | 保存オブジェクトから、指定した番号の値を消したバイト列（9.15.3）。body と署名は元のまま。
復号の鍵を持つ端末なら、書いた端末でなくても消せる。
-}
withoutValues
    :: KeyStore -> UUID -> BookId -> Set Int -> ByteString -> IO (Either String LBS.ByteString)
withoutValues keys peer (Id repository) targets bytes = case Envelope.inspectEnvelope bytes of
    Left e -> pure (Left (describeFailure e))
    Right inspected ->
        required keys repository peer (DataKey (Envelope.keyVersion (Envelope.inspectedHeader inspected))) >>= \case
            Left e -> pure (Left (describeFailure e))
            Right dek -> fmap LBS.fromStrict <$> Envelope.replaceValues repository dek (eraseValues targets) bytes


{- | 署名（署名なしの統合 Tx は署名の欄の形）と平文の正規形を検証した保存オブジェクト。
'verifyObject' と、この端末の検証の証明を伴う 'decodeKnownObject' だけが作る（構成子は公開しない）。
-}
data VerifiedObject = VerifiedObject {
    verifiedKind :: Text
    , verifiedBody :: Value
    -- ^ 署名の外に置いた値を戻した body（9.15.3）
    , verifiedSigned :: Value
    -- ^ 署名した body（抹消できる値はハッシュ。承認・所有の証明のダイジェストの対象）
    , verifiedBodyBytes :: ByteString
    -- ^ 署名した body の正規形のバイト列（'TxDigest' はこの SHA-256）
    , verifiedSlots :: Int
    -- ^ 抹消できる値の数（消えているものを含む）
    , verifiedErased :: Set Int
    -- ^ 消えている値の番号
    , verifiedAttestation :: Attestation
    -- ^ 次に同じファイルを読むときに検証を省くための証明（状態キャッシュに置く）
    }
    deriving stock (Eq, Show)


-- | 証明が指すファイルのバイト列のハッシュ（状態キャッシュに書くため）。
attestedFile :: Attestation -> ObjectHash
attestedFile (Attestation hash) = hash


-- | 復号し、署名と正規形を検証する。
verifyObject
    :: KeyStore -> UUID -> BookId -> Maybe UUID -> ByteString -> IO (Either ObjectFailure VerifiedObject)
verifyObject keys peer (Id repository) expected bytes = case Envelope.inspectEnvelope bytes of
    Left e -> pure (Left e)
    Right inspected
        | header <- Envelope.inspectedHeader inspected
        , Envelope.repository header /= repository || any (/= Envelope.objectId header) expected ->
            pure (Left ForeignObject)
        | otherwise -> do
            dek <-
                required keys repository peer (DataKey (Envelope.keyVersion (Envelope.inspectedHeader inspected)))
            -- 一度だけ復号し、署名者の欄で署名なし（統合 Tx）か署名付きかを分ける
            case dek >>= (\k -> Envelope.openInspected repository expected k inspected) of
                Left e -> pure (Left e)
                Right (Envelope.UnsignedObject contents) -> pure (verified contents)
                Right (Envelope.SignedObject author epoch _ verify) -> do
                    -- ピンは端末の登録時の Epoch に置く。Epoch が進んだ後の Tx は、
                    -- その Epoch 以下で最も新しいピンで確かめる（新しい鍵で戻った端末の
                    -- 古い Tx が、新しい鍵では検証できないようにするため）。
                    pinned <- pinnedSigner keys repository peer author epoch
                    pure do
                        key <- pinned
                        case Ed.publicKey key of
                            CryptoFailed _ -> Left (SignatureRejected "登録された公開鍵が不正")
                            CryptoPassed public -> verify public >>= verified
    where
        verified = verifiedFrom (Attestation (sha256 bytes))


decodeObject
    :: KeyStore -> UUID -> BookId -> Maybe UUID -> ByteString -> IO (Either String (Text, Value))
decodeObject keys peer book expected bytes =
    bimap describeFailure (\v -> (verifiedKind v, verifiedBody v))
        <$> verifyObject keys peer book expected bytes


{- | この端末が以前に検証したオブジェクト（@attestation@）を、署名と正規形の検証を省いて読む（9.13.1）。
バイト列が証明のハッシュと違えば（差し替え・壊れ）読まない（呼び出し側は 'verifyObject' で検証し直す）。
同じバイト列なら、復号の結果も検証済みのものと同じである。body の正規形のバイト列は平文から切り出す。
-}
decodeKnownObject
    :: KeyStore
    -> UUID
    -> BookId
    -> Maybe UUID
    -> Attestation
    -> ByteString
    -> IO (Either ObjectFailure VerifiedObject)
decodeKnownObject keys peer (Id repository) expected attestation@(Attestation hash) bytes
    | sha256 bytes /= hash = pure (Left (BrokenObject "検証したときとファイルが違う"))
    | otherwise = case Envelope.inspectEnvelope bytes of
        Left e -> pure (Left e)
        Right inspected -> do
            dek <-
                required keys repository peer (DataKey (Envelope.keyVersion (Envelope.inspectedHeader inspected)))
            pure do
                opened <- dek >>= \k -> Envelope.openInspected repository expected k inspected
                case opened of
                    Envelope.UnsignedObject contents -> verifiedFrom attestation contents
                    Envelope.SignedObject _ _ contents _ -> verifiedFrom attestation contents


-- | 署名の外に置いた値を、署名したハッシュと照合して body に戻す。一致しなければ読まない。
verifiedFrom :: Attestation -> Envelope.Contents -> Either ObjectFailure VerifiedObject
verifiedFrom attestation contents = do
    filled <-
        first BrokenObject $
            fillBody (SealedBody (Envelope.contentsBody contents) (Envelope.contentsValues contents))
    pure
        VerifiedObject {
            verifiedKind = Envelope.contentsKind contents
            , verifiedBody = filledBody filled
            , verifiedSigned = Envelope.contentsBody contents
            , verifiedBodyBytes = Envelope.contentsBodyBytes contents
            , verifiedSlots = filledSlots filled
            , verifiedErased = filledErased filled
            , verifiedAttestation = attestation
            }


pinnedSigner
    :: KeyStore -> UUID -> UUID -> UUID -> Word32 -> IO (Either ObjectFailure ScrubbedBytes)
pinnedSigner keys repository peer author epoch
    | epoch == 0 = pure (Left KeyNotHeld)
    | otherwise =
        readKey keys repository peer (TrustedSigner author epoch) >>= \case
            Left _ -> pure (Left KeyStoreUnreadable)
            Right (Just key) -> pure (Right key)
            Right Nothing
                | epoch == 1 -> pure (Left KeyNotHeld)
                | otherwise -> pinnedSigner keys repository peer author (epoch - 1)


required :: KeyStore -> UUID -> UUID -> KeySlot -> IO (Either ObjectFailure ScrubbedBytes)
required keys repository peer slot =
    readKey keys repository peer slot >>= \case
        Left _ -> pure (Left KeyStoreUnreadable)
        Right Nothing -> pure (Left KeyNotHeld)
        Right (Just key) -> pure (Right key)
