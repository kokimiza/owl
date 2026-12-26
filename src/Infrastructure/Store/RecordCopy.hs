{- | 記録の写し（設計書 9.13.5）：検証と変換を終えた Tx を、Pack ごとに、速く読める形で置いた派生データ。

「この端末が、このバイト列の Pack のすべてのオブジェクトを検証し、この Tx を得た」ことの証明を兼ねる。
書いてよいのは検証を通した読込（'Infrastructure.Store.Tx.Load'）だけ（'LayerSpec' で import を確かめる）。

* 鍵は、この端末の署名鍵から導く（'recordCopyKey'）。DEK を共有する他の端末には作れない
* Pack の名前とファイルのハッシュ・形式の版・OWL の版・型の形の指紋を、認証する付加データに含める。一つでも違えば
  復号できず、写しがないものとして Pack を検証し直す
* 会計の値を含む。値の抹消（9.15.3）で Pack が置き換わると使えなくなり、'discardStaleCopies' が消す
-}
module Infrastructure.Store.RecordCopy
    ( PackSource
    , packSource
    , CopiedPack
    , recordCopyKey
    , recordCopyPath
    , loadRecordCopy
    , saveRecordCopy
    , discardStaleCopies
    )
where

import Control.Exception (IOException, try)
import Data.ByteArray (ScrubbedBytes)
import Data.ByteString (ByteString)
import Data.Foldable (for_)
import Data.UUID.Types (UUID)
import Data.Version (showVersion)
import System.Directory (doesDirectoryExist, listDirectory, removePathForcibly)
import System.FilePath (takeBaseName, takeFileName, (<.>), (</>))

import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BC
import Data.ByteString.Lazy qualified as LBS
import Data.Set qualified as Set
import Data.Text.Encoding qualified as TE
import Data.UUID.Types qualified as UUID

import Domain.Book (BookId)
import Domain.Shared.Digest (ObjectHash, digestHex, sha256)
import Domain.Shared.Id (Id (..))
import Infrastructure.Codec.Compact (compactFingerprint, decodeCompact, encodeCompact)
import Infrastructure.Store.Layout (cacheDir)
import Infrastructure.Store.SealedCache (openSealed, saveSealed)
import Infrastructure.Store.Tx.Stored (StoredTx)
import Paths_owl (version)

import Infrastructure.Crypto qualified as Crypto


-- | 読んだ Pack のファイル：場所と、バイト列のハッシュ。
data PackSource = PackSource !FilePath !ObjectHash
    deriving stock (Eq, Show)


packSource :: FilePath -> ByteString -> PackSource
packSource file bytes = PackSource file (sha256 bytes)


-- | Pack の中の順の、オブジェクトの ID と Tx。Tx でないオブジェクトは 'Nothing'（Pack から読む）。
type CopiedPack = [(UUID, Maybe StoredTx)]


recordCopiesDir :: FilePath -> FilePath
recordCopiesDir root = cacheDir root </> "records"


recordCopyPath :: FilePath -> FilePath -> FilePath
recordCopyPath root pack = recordCopiesDir root </> takeBaseName pack <.> "owlcopy"


-- | 写しの鍵。検証の証明のキャッシュ（9.13.1）とは用途を分ける。
recordCopyKey :: ScrubbedBytes -> BookId -> ScrubbedBytes
recordCopyKey seed (Id book) = Crypto.deriveDeviceKey seed (purpose <> LBS.toStrict (UUID.toByteString book))


purpose :: ByteString
purpose = "owl/record-copy/1"


aad :: PackSource -> ByteString
aad (PackSource pack hash) =
    BS.intercalate
        "/"
        [ purpose
        , BC.pack (showVersion version)
        , hexOf shape
        , BC.pack (takeFileName pack)
        , hexOf hash
        ]
    where
        hexOf = TE.encodeUtf8 . digestHex


-- | 写す型の形の指紋。一度だけ求める。
shape :: ObjectHash
shape = compactFingerprint @CopiedPack


-- | この Pack の写し。ない・認証できない・読めなければ 'Nothing'。
loadRecordCopy :: ScrubbedBytes -> FilePath -> PackSource -> IO (Maybe CopiedPack)
loadRecordCopy key root source@(PackSource pack _) =
    (>>= decodeCompact) <$> openSealed key (aad source) (recordCopyPath root pack)


saveRecordCopy :: ScrubbedBytes -> FilePath -> PackSource -> CopiedPack -> IO ()
saveRecordCopy key root source@(PackSource pack _) =
    saveSealed key (aad source) (recordCopyPath root pack) . encodeCompact


{- | 今ある Pack の写しでないファイルを消す（抹消で置き換えた Pack の写し、中断した書込の一時ファイル）。
消せなくても読込は止めない。写しは Pack のハッシュが合わなければ使わないので、残っても値は帳簿に戻らない。
-}
discardStaleCopies :: FilePath -> [FilePath] -> IO ()
discardStaleCopies root packs = do
    exists <- doesDirectoryExist (recordCopiesDir root)
    present <-
        if exists
            then either (const []) id <$> try @IOException (listDirectory (recordCopiesDir root))
            else pure []
    for_ (filter (`Set.notMember` current) present) \name ->
        try @IOException (removePathForcibly (recordCopiesDir root </> name))
    where
        current = Set.fromList (map (takeFileName . recordCopyPath root) packs)
