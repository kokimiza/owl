{- | 端末の鍵で封をした、派生データのファイル（設計書 9.13）。

読めない・認証できないものは、ないものとして扱う。書けなくても帳簿の処理は止めない（次に開くときに作り直す）。
-}
module Infrastructure.Store.SealedCache
    ( openSealed
    , saveSealed
    )
where

import Control.Exception (IOException, bracketOnError, try)
import Control.Monad (void)
import Data.ByteArray (ScrubbedBytes)
import Data.ByteString (ByteString)
import System.Directory (createDirectoryIfMissing, removeFile)
import System.FilePath (takeDirectory)
import System.IO (hClose, openBinaryTempFile)

import Data.ByteString qualified as BS

import Infrastructure.Store.Layout (readStrict, renameDurably)

import Infrastructure.Crypto qualified as Crypto


-- | この鍵と付加データで封をしたファイルの中身。ない・読めない・認証できなければ 'Nothing'。
openSealed :: ScrubbedBytes -> ByteString -> FilePath -> IO (Maybe ByteString)
openSealed key aad path = do
    file <- try @IOException (readStrict path)
    pure do
        bytes <- either (const Nothing) Just file
        let
            (nonce, sealed) = BS.splitAt 24 bytes
        either (const Nothing) Just (Crypto.open key nonce aad sealed)


{- | 封をしてファイルを置き換える。
捨てるのは暗号化と IO の失敗だけで、非同期例外は通す。暗号化に失敗したら書かない。
-}
saveSealed :: ScrubbedBytes -> ByteString -> FilePath -> ByteString -> IO ()
saveSealed key aad path plain =
    Crypto.seal key aad plain >>= \case
        Left _ -> pure ()
        Right (nonce, cipher) -> void (try @IOException (replaceFile path (nonce <> cipher)))


{- | 同じフォルダに一意な名前の一時ファイルを作って書き、名前の変更で置き換える。
失敗・例外のときは一時ファイルを消し、元のファイルはそのまま残る（強制終了・電源断で残った一時ファイルは読まれず、害はない）。
-}
replaceFile :: FilePath -> ByteString -> IO ()
replaceFile path bytes = do
    createDirectoryIfMissing True (takeDirectory path)
    bracketOnError (openBinaryTempFile (takeDirectory path) "sealed.tmp") discard \(tmp, h) -> do
        BS.hPut h bytes
        hClose h
        renameDurably True tmp path
    where
        -- 後始末の失敗で元の失敗を隠さない。Windows では開いたままのファイルを消せないので、先に閉じる
        discard (tmp, h) = do
            _ <- try @IOException (hClose h)
            void (try @IOException (removeFile tmp))
