-- | 同梱のデータの場所の候補（Infrastructure.DataFile）。
module Infrastructure.DataFileSpec (spec) where

import System.FilePath ((</>))
import Test.Hspec

import Infrastructure.DataFile (dataFileCandidates)


spec :: Spec
spec = describe "dataFileCandidates" $ do
    let
        relative = "rules" </> "jp" </> "rule-set.toml"
        installed = "share" </> relative
        exe = "work" </> "dist" </> "owl.exe"
        cwd = "home" </> "book"
        candidates = dataFileCandidates relative installed exe cwd
    it
        "tries the data directory first, then the executable's and the working folder's ancestors, nearest first"
        $ candidates
            `shouldBe` [ installed
                       , "work" </> "dist" </> relative
                       , "work" </> relative
                       , "." </> relative
                       , "home" </> "book" </> relative
                       , "home" </> relative
                       , "." </> relative
                       ]
    it "stops at the root of an absolute path" $
        length (dataFileCandidates relative installed ("/" </> "a" </> "b" </> "owl") ("/" </> "c"))
            `shouldSatisfy` (<= 7)
