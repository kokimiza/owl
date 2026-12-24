{- | OS による違いをテストで扱う唯一の場所。OS の名前ではなく、製品がその機能を持つかで判断する。
OS にない機能のテストは、ここに確認を足し、理由を示して保留にする（黙って飛ばさない）。
-}
module Support.Platform (hushwayExecutable, shittakaExecutable, runHledger, runBeancount, within) where

import Data.Text (Text)
import System.Directory (doesFileExist, exeExtension, findExecutable)
import System.Environment (lookupEnv)
import System.Exit (ExitCode (..))
import System.FilePath ((<.>), (</>))
import System.IO (IOMode (WriteMode), withFile)
import System.Info (os)
import System.Process
    ( CreateProcess (..)
    , StdStream (UseHandle)
    , proc
    , waitForProcess
    , withCreateProcess
    )
import System.Timeout (timeout)
import Test.Hspec

import Data.ByteString qualified as BS
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE

import Support.TempDir (withTempDir)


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


{- | 実物の hledger（@OWL_HLEDGER@、なければ PATH）に仕訳帳を読ませ、引数ごとの出力の行を返す。
hledger は OWL の部品ではないので、ない環境では保留にする。@OWL_HLEDGER@ を指定したのに動かなければ失敗にする。
-}
runHledger :: Text -> [[String]] -> IO [[Text]]
runHledger journal commands = do
    specified <- lookupEnv "OWL_HLEDGER"
    found <- maybe (findExecutable "hledger") (pure . Just) specified
    case found of
        Nothing -> [] <$ pendingWith "hledger is not installed (set OWL_HLEDGER or add it to PATH)"
        Just hledger -> withTempDir \dir -> do
            BS.writeFile (dir </> "owl.journal") (TE.encodeUtf8 journal)
            traverse (run dir hledger) commands
    where
        run dir hledger arguments = do
            let
                base = ["-f", "owl.journal"] <> arguments
                -- hledger は端末の文字コードで読む。Windows では UTF-8 に切り替えてから動かす
                command
                    | os == "mingw32" = proc "cmd" (["/d", "/c", "chcp", "65001", ">nul", "&&", hledger] <> base)
                    | otherwise = proc hledger base
                output = dir </> "out.txt"
            -- 出力は文字コードの変換を受けないよう、ファイルで受け取る
            code <- withFile output WriteMode \h ->
                withCreateProcess
                    command {cwd = Just dir, std_out = UseHandle h, std_err = UseHandle h}
                    \_ _ _ process -> waitForProcess process
            text <- T.filter (/= '\r') . TE.decodeUtf8Lenient <$> BS.readFile output
            case code of
                ExitSuccess -> pure (T.lines text)
                ExitFailure _ -> fail ("hledger " <> unwords arguments <> " failed: " <> T.unpack text)


-- | 別のプロセス・スレッドを待つテストに上限（秒）を付ける。待ち続けずに、時間切れとして失敗させる。
within :: Int -> Spec -> Spec
within seconds = around_ \test ->
    timeout (seconds * 1000000) test
        >>= maybe (expectationFailure ("no result in " <> show seconds <> " s")) pure


{- | 実物の Beancount（@OWL_BEANCOUNT@、なければ PATH の bean-check）に読ませる。
Beancount は OWL の部品ではないので、ない環境では保留にする。
-}
runBeancount :: Text -> IO ()
runBeancount journal = do
    specified <- lookupEnv "OWL_BEANCOUNT"
    found <- maybe (findExecutable "bean-check") (pure . Just) specified
    case found of
        Nothing -> pendingWith "beancount is not installed (set OWL_BEANCOUNT or add bean-check to PATH)"
        Just beanCheck -> withTempDir \dir -> do
            BS.writeFile (dir </> "owl.beancount") (TE.encodeUtf8 journal)
            let
                output = dir </> "out.txt"
            code <- withFile output WriteMode \h ->
                withCreateProcess
                    (proc beanCheck ["owl.beancount"]) {
                        cwd = Just dir
                        , std_out = UseHandle h
                        , std_err = UseHandle h
                        }
                    \_ _ _ process -> waitForProcess process
            text <- T.filter (/= '\r') . TE.decodeUtf8Lenient <$> BS.readFile output
            case code of
                ExitSuccess -> pure ()
                ExitFailure _ -> fail ("bean-check failed: " <> T.unpack text)
