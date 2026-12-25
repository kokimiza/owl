-- | 起動できないときの知らせと使い方
module Interface.Tui.Launch
    ( showUsage
    , failLaunch
    , failDevice
    )
where

import Data.Foldable (traverse_)
import System.Exit (ExitCode (..), exitSuccess, exitWith)
import System.IO (hPutStrLn, stderr)

import Data.Text qualified as T

import Interface.Catalog.Launch (deviceUnusableText, helpHintText, launchErrorText, usageText)
import Interface.Cli (LaunchError (..), Misuse (..))
import Interface.Preferences (loadLanguage)


-- | 使い方を、利用者が選んだ言語で標準出力に示す（@owl --help@）。
showUsage :: IO ()
showUsage = do
    lang <- loadLanguage
    putStrLn (T.unpack (usageText lang))


-- | 起動の引数の誤りを、利用者が選んだ言語で示して終わる（使い方を尋ねただけなら成功とする）。
failLaunch :: LaunchError -> IO a
failLaunch e = do
    lang <- loadLanguage
    case e of
        Misused HelpAsked _ -> putStrLn (T.unpack (launchErrorText lang e)) *> exitSuccess
        _ -> do
            traverse_ (hPutStrLn stderr . T.unpack) [launchErrorText lang e, helpHintText lang]
            exitWith (ExitFailure 2)


-- | この端末の ID を使えないことを示して終わる（終了コード 4：環境の失敗）。
failDevice :: FilePath -> IO a
failDevice path = do
    lang <- loadLanguage
    hPutStrLn stderr (T.unpack (deviceUnusableText lang path))
    exitWith (ExitFailure 4)
