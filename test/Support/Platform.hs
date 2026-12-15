{- | OS による違いをテストで扱う唯一の場所。OS の名前ではなく、製品がその機能を持つかで判断する。
OS にない機能のテストは、ここに確認を足し、理由を示して保留にする（黙って飛ばさない）。
-}
module Support.Platform (hushwayExecutable, shittakaExecutable, within) where

import System.Directory (doesFileExist, exeExtension)
import System.Environment (lookupEnv)
import System.FilePath ((<.>), (</>))
import System.Timeout (timeout)
import Test.Hspec


-- | ビルドした hushway（@OWL_HUSHWAY@、なければ @crates/target/debug/@）。なければ保留にせず失敗にする。
hushwayExecutable :: IO FilePath
hushwayExecutable = builtComponent "hushway" "OWL_HUSHWAY"


-- | ビルドした shittaka（@OWL_SHITTAKA@、なければ @crates/target/debug/@）。なければ保留にせず失敗にする。
shittakaExecutable :: IO FilePath
shittakaExecutable = builtComponent "shittaka" "OWL_SHITTAKA"


builtComponent :: String -> String -> IO FilePath
builtComponent name variable = do
    path <-
        maybe ("crates" </> "target" </> "debug" </> name <.> exeExtension) id <$> lookupEnv variable
    found <- doesFileExist path
    if found
        then pure path
        else fail (name <> " not found (cargo build -p " <> name <> "): " <> path)


-- | 別のプロセス・スレッドを待つテストに上限（秒）を付ける。待ち続けずに、時間切れとして失敗させる。
within :: Int -> Spec -> Spec
within seconds = around_ \test ->
    timeout (seconds * 1000000) test
        >>= maybe (expectationFailure ("no result in " <> show seconds <> " s")) pure
