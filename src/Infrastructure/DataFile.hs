{- | 同梱のデータ（@owl.cabal@ の @data-files@）の場所を探す。

通常はデータディレクトリ（@owl_datadir@）にある。dist-newstyle の実行ファイルを直接叩く開発時など、
そこに無い場合は、実行ファイルの祖先・作業フォルダの祖先（近い順）から探す。
-}
module Infrastructure.DataFile
    ( findDataFile
    , dataFileCandidates
    )
where

import Control.Monad (filterM)
import Data.Maybe (listToMaybe)
import System.Directory (doesFileExist, getCurrentDirectory)
import System.Environment (getExecutablePath)
import System.FilePath (takeDirectory, (</>))

import Paths_owl (getDataFileName)


-- | 見つかった場所。見つからなければ、探した場所（利用者に示す）。
findDataFile :: FilePath -> IO (Either [FilePath] FilePath)
findDataFile relative = do
    installed <- getDataFileName relative
    exe <- getExecutablePath
    cwd <- getCurrentDirectory
    let
        candidates = dataFileCandidates relative installed exe cwd
    existing <- filterM doesFileExist candidates
    pure (maybe (Left candidates) Right (listToMaybe existing))


-- | 候補：データディレクトリ、実行ファイルの祖先、作業フォルダの祖先（近い順。根で止まる）。
dataFileCandidates :: FilePath -> FilePath -> FilePath -> FilePath -> [FilePath]
dataFileCandidates relative installed exe cwd =
    installed : [ancestor </> relative | start <- [takeDirectory exe, cwd], ancestor <- ancestors start]
    where
        ancestors dir =
            let
                parent = takeDirectory dir
            in
                dir : if parent == dir then [] else ancestors parent
