{- | 状態キャッシュ（設計書 9.13.1）。派生データであり、読めなければ黙って捨てて正本から作り直す。

置くもの：

- 再生済みの 'BookState' と、それが覆う Tx の集合（@txs@）
- 覆う Tx のうち末端のものの TxDigest（@tips@）。TxDigest は親の TxDigest を含むので、覆う Tx の内容すべてに対応する
- 覆う Tx のオブジェクトごとの、この端末の検証の証明（ファイルのバイト列のハッシュ、'Attestation'）

使ってよいのは、次のすべてが成り立つときだけ（'Infrastructure.Store.Tx' が確かめる）：

- この端末だけが持つ鍵（自端末の署名鍵から導く。'stateCacheKey'）で認証して復号できた。DEK を共有する他の端末には作れない
- OWL の版と形式の版が同じ
- @txs@ が現在の線形化の接頭辞で、その末端の TxDigest（オブジェクトのバイト列から計算し直したもの）が @tips@ と一致する

検証の証明が一致するオブジェクトは、署名と正規形の検証を省いて復号だけする。TxDigest はキャッシュに置かず、
毎回、復号した平文の body のバイト列から計算し直す。どれか一つでも合わなければキャッシュ全体を使わず、
すべてを検証・再生して書き直す。
-}
module Infrastructure.Store.StateCache
    ( StateCache (..)
    , stateCachePath
    , stateCacheKey
    , readStateCache
    , writeStateCache
    )
where

import Control.Exception (IOException, bracketOnError, try)
import Control.Monad (unless, void)
import Data.Aeson (Value, object, withObject, (.:), (.=))
import Data.Aeson.Types (Parser, parseMaybe)
import Data.ByteArray (ScrubbedBytes)
import Data.ByteString (ByteString)
import Data.Map.Strict (Map)
import Data.Set (Set)
import Data.Text (Text)
import Data.UUID.Types (UUID)
import Data.Version (showVersion)
import System.Directory (createDirectoryIfMissing, removeFile)
import System.FilePath ((</>))
import System.IO (hClose, openBinaryTempFile)

import Data.Aeson qualified as Aeson
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.UUID.Types qualified as UUID

import Domain.Book (BookId, BookState)
import Domain.Shared.Digest (TxDigest, digestHex, parseSha256)
import Domain.Shared.Id (Id (..), Kind (KTx))
import Infrastructure.Codec (Stored (..), parseStored)
import Infrastructure.Store.Attestation (Attestation (..))
import Infrastructure.Store.Layout (cacheDir, readStrict, renameDurably)
import Paths_owl (version)

import Infrastructure.Crypto qualified as Crypto


-- | 覆う Tx（'cacheTxs'）とその末端の TxDigest（'cacheTips'）、再生した状態、保存オブジェクトの ID ごとのこの端末の検証の証明。
data StateCache = StateCache {
    cacheTips :: Set TxDigest
    , cacheTxs :: Set (Id 'KTx)
    , cacheState :: BookState
    , cacheObjects :: Map UUID Attestation
    }
    deriving stock (Eq, Show)


stateCachePath :: FilePath -> FilePath
stateCachePath root = cacheDir root </> "state.bin"


{- | キャッシュの鍵：この端末の署名鍵の seed から帳簿ごとに導く（'Crypto.deriveDeviceKey'）。
組織で共有する DEK は使わない（DEK を持つ他の端末が、この端末の検証の証明を作れないようにする）。
-}
stateCacheKey :: ScrubbedBytes -> BookId -> ScrubbedBytes
stateCacheKey seed (Id book) = Crypto.deriveDeviceKey seed (aad <> LBS.toStrict (UUID.toByteString book))


aad :: ByteString
aad = "owl/state-cache/2"


{- | キャッシュの形式の版。OWL の版（'version'）と合わせて鍵にする（設計書 9.13.1）。'BookState' の形か、イベントの反映（'applyEvent'）・再生で除外する Tx の結果を変えたら上げる。
古い版のキャッシュは読まずに捨て、正本から再生し直す（形が偶然読めても、古い反映の結果を使わない）。
-}
cacheFormat :: Int
cacheFormat = 8


-- * ファイル


-- | 読めない・復号できない・形の合わないキャッシュは 'Nothing'（派生データなので、正本から作り直す）。
readStateCache :: ScrubbedBytes -> FilePath -> IO (Maybe StateCache)
readStateCache key root = do
    file <- try @IOException (readStrict (stateCachePath root))
    pure do
        bytes <- either (const Nothing) Just file
        let
            (nonce, sealed) = BS.splitAt 24 bytes
        plain <- either (const Nothing) Just (Crypto.open key nonce aad sealed)
        decodeCache plain


{- | キャッシュを置き換える。書けなくても帳簿の処理は止めない（派生データ。次に開くときに作り直す）。
捨てるのは暗号化と IO の失敗だけで、非同期例外は通す。暗号化に失敗したら書かない。
-}
writeStateCache :: ScrubbedBytes -> FilePath -> StateCache -> IO ()
writeStateCache key root cache = do
    sealed <- Crypto.seal key aad (encodeCache cache)
    case sealed of
        Left _ -> pure ()
        Right (nonce, cipher) -> void (try @IOException (replaceCache root (nonce <> cipher)))


{- | 同じフォルダに一意な名前の一時ファイルを作って書き、名前の変更で置き換える。
失敗・例外のときは一時ファイルを消し、元のキャッシュはそのまま残る（強制終了・電源断で残った一時ファイルは読まれず、害はない）。
-}
replaceCache :: FilePath -> ByteString -> IO ()
replaceCache root bytes = do
    createDirectoryIfMissing True (cacheDir root)
    bracketOnError (openBinaryTempFile (cacheDir root) "state.tmp") discard \(tmp, h) -> do
        BS.hPut h bytes
        hClose h
        renameDurably True tmp (stateCachePath root)
    where
        -- 後始末の失敗で元の失敗を隠さない。Windows では開いたままのファイルを消せないので、先に閉じる
        discard (tmp, h) = do
            _ <- try @IOException (hClose h)
            void (try @IOException (removeFile tmp))


-- * 符号化（純粋）


encodeCache :: StateCache -> ByteString
encodeCache cache =
    BS.toStrict
        ( Aeson.encode
            ( object
                [ "format" .= cacheFormat
                , "owl" .= showVersion version
                , "tips" .= map digestHex (Set.toList (cacheTips cache))
                , "txs" .= [UUID.toText uuid | Id uuid <- Set.toList (cacheTxs cache)]
                , "state" .= toStored (cacheState cache)
                , "objects" .= map encodeObject (Map.toList (cacheObjects cache))
                ]
            )
        )
    where
        encodeObject (objectId, Attestation file) =
            object ["id" .= UUID.toText objectId, "file" .= digestHex file]


decodeCache :: ByteString -> Maybe StateCache
decodeCache plain = Aeson.decodeStrict plain >>= parseMaybe parseCache


-- | 一つでも読めない・重複した要素があれば、キャッシュ全体を使わない（どれを採るかを黙って選ばない）。
parseCache :: Value -> Parser StateCache
parseCache = withObject "state-cache" \o -> do
    format <- o .: "format"
    built <- o .: "owl"
    unless
        (format == cacheFormat && built == showVersion version)
        (fail "another cache format or OWL version")
    tips <- o .: "tips" >>= traverse (element "tip digest" parseSha256) >>= distinctSet "tip"
    txs <-
        o .: "txs"
            >>= traverse (element "transaction ID" (fmap Id . UUID.fromText))
            >>= distinctSet "transaction"
    state <- o .: "state" >>= either fail pure . parseStored
    objects <- o .: "objects" >>= traverse parseObject >>= distinctMap
    pure StateCache {cacheTips = tips, cacheTxs = txs, cacheState = state, cacheObjects = objects}
    where
        parseObject = withObject "object" \o -> do
            objectId <- o .: "id" >>= element "object ID" UUID.fromText
            file <- o .: "file" >>= element "object file digest" parseSha256
            pure (objectId, Attestation file)
        distinctSet what values = do
            let
                set = Set.fromList values
            unless (Set.size set == length values) (fail ("duplicate " <> what))
            pure set
        distinctMap pairs = do
            let
                table = Map.fromList pairs
            unless (Map.size table == length pairs) (fail "duplicate object")
            pure table


element :: String -> (Text -> Maybe a) -> Text -> Parser a
element what parse raw = maybe (fail ("malformed " <> what)) pure (parse raw)
