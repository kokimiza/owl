-- | テストごとの一時ディレクトリ（終了時に削除する）。
module Support.TempDir (withTempDir, copyDirectory) where

import Control.Exception (bracket)
import Data.Foldable (for_)
import System.Directory
    ( copyFile
    , createDirectory
    , createDirectoryIfMissing
    , doesDirectoryExist
    , getTemporaryDirectory
    , listDirectory
    , removePathForcibly
    )
import System.FilePath ((</>))

import Data.UUID.Types qualified as UUID

import Domain.Shared.Id (Id (..))
import Infrastructure.IdGen (generateId)


withTempDir :: (FilePath -> IO a) -> IO a
withTempDir = bracket acquire release
    where
        acquire = do
            tmp <- getTemporaryDirectory
            Id u <- generateId
            let
                dir = tmp </> ("owl-test-" <> UUID.toString u)
            createDirectory dir
            pure dir
        -- 読み取り専用のものも消す（Windows は読み取り専用のファイルを、POSIX は書けないフォルダの中身を、そのままでは消せない）
        release = removePathForcibly


-- | フォルダを中身ごと写す（共有のフィクスチャを、テストごとに壊してよい複製にする）。
copyDirectory :: FilePath -> FilePath -> IO ()
copyDirectory from to = do
    createDirectoryIfMissing True to
    names <- listDirectory from
    for_ names \name -> do
        directory <- doesDirectoryExist (from </> name)
        if directory
            then copyDirectory (from </> name) (to </> name)
            else copyFile (from </> name) (to </> name)
