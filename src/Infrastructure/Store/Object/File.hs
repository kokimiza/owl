-- | 保存オブジェクトのファイルの場所と一覧（設計書 9.1.1）。
module Infrastructure.Store.Object.File
    ( objectPath
    , objectCandidates
    , objectFiles
    )
where

import Control.Monad (filterM)
import Data.Traversable (for)
import Data.UUID.Types (UUID)
import System.Directory (doesDirectoryExist, doesFileExist, listDirectory)
import System.FilePath (dropExtension, takeExtension, (</>))

import Data.UUID.Types qualified as UUID

import Infrastructure.Store.Layout (objectsDir)


-- | @store/objects/<先頭2文字>/<object-id>.owl@
objectPath :: FilePath -> UUID -> FilePath
objectPath root objectId = objectsDir root </> take 2 name </> (name <> ".owl")
    where
        name = UUID.toString objectId


{- | オブジェクトの候補：@store/objects/@ の下の @.owl@ の名前（ID の順。順序の根拠には使わない）。
名前が ID でないものは 'Nothing' で返す（壊れたものとして報告する）。

名前だけで選び、ファイルごとに属性を問い合わせない（Windows では 1 件ごとの負担が大きい。設計書 12.4）。
そのため @.owl@ の名前のフォルダも含む。これを使うのは、候補をすべて読み、ファイルとして読めないものを
壊れたオブジェクトとして扱う読込（'Infrastructure.Store.Tx.loadBook'）だけにする。中身を読まずに
「持っている」とみなす使い方（同期の目録など）は 'objectFiles' を使う。
-}
objectCandidates :: FilePath -> IO [(Maybe UUID, FilePath)]
objectCandidates root = do
    exists <- doesDirectoryExist (objectsDir root)
    if not exists
        then pure []
        else do
            shards <- map (objectsDir root </>) <$> listDirectory (objectsDir root)
            dirs <- filterM doesDirectoryExist shards
            concat <$> for dirs \dir -> do
                names <- listDirectory dir
                pure
                    [(UUID.fromString (dropExtension name), dir </> name) | name <- names, takeExtension name == ".owl"]


-- | オブジェクトのファイル：候補（'objectCandidates'）のうち、通常のファイルであるもの。
objectFiles :: FilePath -> IO [(Maybe UUID, FilePath)]
objectFiles root = objectCandidates root >>= filterM (doesFileExist . snd)
