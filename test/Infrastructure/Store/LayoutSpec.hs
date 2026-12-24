-- | 保存先のフォルダの道具（9.5・12.4）：複数のファイルの同時の読込。
module Infrastructure.Store.LayoutSpec (spec) where

import Data.Foldable (for_)
import System.Directory (createDirectory)
import System.FilePath ((</>))
import Test.Hspec

import Data.ByteString.Char8 qualified as BC

import Infrastructure.Store.Layout (readAllResults)
import Support.TempDir (withTempDir)


spec :: Spec
spec = describe "Infrastructure.Store.Layout 12.4 複数のファイルを同時に読む" $ do
    it "returns the contents in the order of the paths, with more files than threads" $
        withTempDir \dir -> do
            let
                names = [dir </> ("f" <> show i) | i <- [1 :: Int .. 50]]
            for_ (zip [1 :: Int ..] names) \(i, path) -> BC.writeFile path (BC.pack (show i))
            fmap (either (const Nothing) Just) <$> readAllResults names
                `shouldReturn` [Just (BC.pack (show i)) | i <- [1 :: Int .. 50]]
    it "reads the same file listed twice" $
        withTempDir \dir -> do
            BC.writeFile (dir </> "a") "x"
            fmap (either (const Nothing) Just) <$> readAllResults [dir </> "a", dir </> "a"]
                `shouldReturn` [Just "x", Just "x"]
    it "returns nothing for no paths" $
        null <$> readAllResults [] `shouldReturn` True
    it
        "returns the read error for exactly the files that cannot be read, and the contents of the others"
        $ withTempDir \dir -> do
            for_ [1 :: Int .. 20] \i -> BC.writeFile (dir </> ("f" <> show i)) "x"
            createDirectory (dir </> "folder")
            results <-
                readAllResults
                    ([dir </> ("f" <> show i) | i <- [1 :: Int .. 20]] <> [dir </> "missing", dir </> "folder"])
            map (either (const Nothing) Just) results
                `shouldBe` replicate 20 (Just "x") <> [Nothing, Nothing]
