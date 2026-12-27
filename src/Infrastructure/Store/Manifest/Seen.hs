-- | ほかの端末の Manifest の見たことのある番号（設計書 9.4.3）。
module Infrastructure.Store.Manifest.Seen
    ( seenFile
    , loadSeen
    , decodeSeen
    , encodeSeen
    , saveSeen
    )
where

import Control.Exception (IOException, try)
import Data.ByteString (ByteString)
import Data.Map.Strict (Map)
import Data.Text (Text)
import Data.UUID.Types (UUID)
import Data.Word (Word64)
import System.Directory (doesFileExist)
import System.FilePath ((</>))

import Data.ByteString.Lazy qualified as LBS
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.UUID.Types qualified as UUID
import Steady.Utf8 qualified as Utf8
import Toml qualified

import Infrastructure.Store.Layout (readStrict, stateDir, writeDurably)


seenFile :: FilePath -> FilePath
seenFile root = stateDir root </> "manifest-seen.toml"


{- | 各端末について最後に受け入れた @seq@。ファイルがなければ空。あるのに読めなければ 'Nothing'
（巻き戻しを検出できないことを知らせる。正本には影響しない。9.1.2）。
-}
loadSeen :: FilePath -> IO (Maybe (Map UUID Word64))
loadSeen root = do
    exists <- doesFileExist (seenFile root)
    bytes <- try @IOException (readStrict (seenFile root))
    pure case bytes of
        _ | not exists -> Just Map.empty
        Right b -> decodeSeen b
        Left _ -> Nothing


-- | 記録のファイルの中身を読む。読めなければ 'Nothing'。
decodeSeen :: ByteString -> Maybe (Map UUID Word64)
decodeSeen bytes = case Utf8.decodeUtf8' bytes of
    Right t
        | Toml.Success _ table <- Toml.decode t
        , Just seen <- traverse (\(k, n) -> (,n) <$> UUID.fromText k) (Map.toList (table :: Map Text Word64)) ->
            Just (Map.fromList seen)
    _ -> Nothing


encodeSeen :: Map UUID Word64 -> ByteString
encodeSeen seen =
    TE.encodeUtf8 . T.unlines $
        "# 各端末について最後に受け入れた Manifest の番号（設計書 9.4.3）。端末ローカル。"
            : ["\"" <> UUID.toText p <> "\" = " <> T.show n | (p, n) <- Map.toAscList seen]


saveSeen :: FilePath -> Map UUID Word64 -> IO ()
saveSeen root = writeDurably root True (seenFile root) . LBS.fromStrict . encodeSeen
