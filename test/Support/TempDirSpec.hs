-- | テストの一時フォルダの後始末のテスト。
module Support.TempDirSpec (spec) where

import System.Directory
    ( createDirectory
    , doesPathExist
    , getPermissions
    , setOwnerWritable
    , setPermissions
    )
import System.FilePath ((</>))
import Test.Hspec

import Data.ByteString qualified as BS

import Support.TempDir (withTempDir)


spec :: Spec
spec = describe "一時フォルダの後始末" $ do
    -- 消せない条件は OS で違う：Windows は読み取り専用のファイル、POSIX は書けないフォルダの中身
    it "removes read-only files and folders" $ do
        used <- withTempDir \dir -> do
            let
                folder = dir </> "folder"
                file = folder </> "file.txt"
            createDirectory folder
            BS.writeFile file "kept"
            protect file
            protect folder
            pure dir
        doesPathExist used `shouldReturn` False
    where
        protect path = getPermissions path >>= setPermissions path . setOwnerWritable False
