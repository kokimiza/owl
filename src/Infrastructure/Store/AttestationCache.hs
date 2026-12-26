{- | 検証の証明のキャッシュ（設計書 9.13.1）。派生データであり、読めなければ黙って捨てて、すべてを検証し直す。

置くのは、保存オブジェクトごとの、この端末の検証の証明（ID とファイルのバイト列のハッシュ、'Attestation'）だけで、
会計の値も再生した状態も置かない。状態は読み込むたびに全件を再生して作る。

使ってよいのは、この端末だけが持つ鍵（自端末の署名鍵から導く。'attestationCacheKey'）で認証して復号でき、OWL の版と
形式の版が同じときだけ。DEK を共有する他の端末には作れない。版は認証する付加データに含めるので、違えば復号できない。

証明のハッシュとファイルのバイト列が一致するオブジェクトは、署名と正規形の検証を省いて復号だけする
（'Infrastructure.Store.Object.decodeKnownObject'）。
-}
module Infrastructure.Store.AttestationCache
    ( attestationCachePath
    , attestationCacheKey
    , loadAttestations
    , saveAttestations
    )
where

import Control.Exception (IOException, bracketOnError, try)
import Control.Monad (guard, void)
import Data.ByteArray (ScrubbedBytes)
import Data.ByteString (ByteString)
import Data.List (unfoldr)
import Data.Map.Strict (Map)
import Data.Maybe (fromMaybe)
import Data.UUID.Types (UUID)
import Data.Version (showVersion)
import System.Directory (createDirectoryIfMissing, removeFile)
import System.FilePath ((</>))
import System.IO (hClose, openBinaryTempFile)

import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BC
import Data.ByteString.Lazy qualified as LBS
import Data.Map.Strict qualified as Map
import Data.Text.Encoding qualified as T
import Data.UUID.Types qualified as UUID

import Domain.Book (BookId)
import Domain.Shared.Digest (digestHex, parseSha256)
import Domain.Shared.Id (Id (..))
import Infrastructure.Store.Attestation (Attestation (..))
import Infrastructure.Store.Layout (cacheDir, readStrict, renameDurably)
import Paths_owl (version)

import Infrastructure.Crypto qualified as Crypto


attestationCachePath :: FilePath -> FilePath
attestationCachePath root = cacheDir root </> "attestations.bin"


{- | キャッシュの鍵：この端末の署名鍵の seed から帳簿ごとに導く（'Crypto.deriveDeviceKey'）。
組織で共有する DEK は使わない（DEK を持つ他の端末が、この端末の検証の証明を作れないようにする）。
-}
attestationCacheKey :: ScrubbedBytes -> BookId -> ScrubbedBytes
attestationCacheKey seed (Id book) = Crypto.deriveDeviceKey seed (purpose <> LBS.toStrict (UUID.toByteString book))


purpose :: ByteString
purpose = "owl/attestation-cache/1"


-- | 認証する付加データ：形式の版と OWL の版。検証の規則は OWL の版で変わりうるので、ほかの版の証明を使わない。
aad :: ByteString
aad = purpose <> "/" <> BC.pack (showVersion version)


-- * ファイル


-- | 読めない・復号できない・形の合わないキャッシュは、証明が一つもないものとする（すべてを検証し直す）。
loadAttestations :: ScrubbedBytes -> FilePath -> IO (Map UUID Attestation)
loadAttestations key root = do
    file <- try @IOException (readStrict (attestationCachePath root))
    pure $ fromMaybe Map.empty do
        bytes <- either (const Nothing) Just file
        let
            (nonce, sealed) = BS.splitAt 24 bytes
        plain <- either (const Nothing) Just (Crypto.open key nonce aad sealed)
        decodeAttestations plain


{- | キャッシュを置き換える。書けなくても帳簿の処理は止めない（派生データ。次に開くときに作り直す）。
捨てるのは暗号化と IO の失敗だけで、非同期例外は通す。暗号化に失敗したら書かない。
-}
saveAttestations :: ScrubbedBytes -> FilePath -> Map UUID Attestation -> IO ()
saveAttestations key root attestations = do
    sealed <- Crypto.seal key aad (encodeAttestations attestations)
    case sealed of
        Left _ -> pure ()
        Right (nonce, cipher) -> void (try @IOException (replaceCache root (nonce <> cipher)))


{- | 同じフォルダに一意な名前の一時ファイルを作って書き、名前の変更で置き換える。
失敗・例外のときは一時ファイルを消し、元のキャッシュはそのまま残る（強制終了・電源断で残った一時ファイルは読まれず、害はない）。
-}
replaceCache :: FilePath -> ByteString -> IO ()
replaceCache root bytes = do
    createDirectoryIfMissing True (cacheDir root)
    bracketOnError (openBinaryTempFile (cacheDir root) "attestations.tmp") discard \(tmp, h) -> do
        BS.hPut h bytes
        hClose h
        renameDurably True tmp (attestationCachePath root)
    where
        -- 後始末の失敗で元の失敗を隠さない。Windows では開いたままのファイルを消せないので、先に閉じる
        discard (tmp, h) = do
            _ <- try @IOException (hClose h)
            void (try @IOException (removeFile tmp))


-- * 符号化（純粋）


-- | 一件は、オブジェクトの ID（16 バイト）とハッシュの 16 進（64 バイト）。ID の順に並べる。
rowLength, idLength :: Int
rowLength = idLength + 64
idLength = 16


encodeAttestations :: Map UUID Attestation -> ByteString
encodeAttestations attestations =
    BS.concat
        [ part
        | (objectId, Attestation file) <- Map.toAscList attestations
        , part <- [LBS.toStrict (UUID.toByteString objectId), T.encodeUtf8 (digestHex file)]
        ]


-- | 一つでも読めない・重複した要素があれば、キャッシュ全体を使わない（どれを採るかを黙って選ばない）。
decodeAttestations :: ByteString -> Maybe (Map UUID Attestation)
decodeAttestations plain = do
    rows <- traverse row (unfoldr next plain)
    let
        table = Map.fromList rows
    guard (Map.size table == length rows)
    pure table
    where
        next rest
            | BS.null rest = Nothing
            | otherwise = Just (BS.splitAt rowLength rest)
        row bytes = do
            let
                (objectId, file) = BS.splitAt idLength bytes
            (,)
                <$> UUID.fromByteString (LBS.fromStrict objectId)
                <*> (Attestation <$> (either (const Nothing) Just (T.decodeUtf8' file) >>= parseSha256))
