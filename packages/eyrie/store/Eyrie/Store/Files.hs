{- | ファイルの操作から、保存先を作る（設計書 4.3）。

ローカルのディスクと、試験の模擬のディスクが、同じ手順を通る。操作の順は、電源断の試験がここで確かめる。
-}
module Eyrie.Store.Files
    ( Files (..)
    , storeOn
    )
where

import Control.Exception (IOException, try)
import Control.Monad (join, unless, void, when)
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.Foldable (traverse_)
import Data.Maybe (isJust, isNothing)
import System.FilePath (takeDirectory, (</>))
import System.IO.Error (isAlreadyInUseError, isFullError, isPermissionError)

import Data.Set qualified as Set

import Eyrie.Store


-- | できなければ 'IOException' を投げる。
data Files = Files {
    readWhole :: FilePath -> IO (Maybe ByteString)
    , namesIn :: FilePath -> IO [FilePath]
    -- ^ フォルダがなければ空
    , writeFresh :: FilePath -> ByteString -> IO ()
    , syncFile :: FilePath -> IO ()
    , giveName :: FilePath -> FilePath -> IO Bool
    -- ^ 既にある名前なら、何もせず偽。元の名前は残ってよい
    , takeOver :: FilePath -> FilePath -> IO ()
    -- ^ 既にある名前を、原子的に置き換える
    , unlink :: FilePath -> IO ()
    -- ^ なければ何もしない
    , makeFolder :: FilePath -> IO ()
    -- ^ 既にあれば何もしない
    , syncFolder :: FilePath -> IO ()
    -- ^ その中の名前の変更を、電源断の後にも残す
    , locked :: forall a. FilePath -> IO a -> IO (Maybe a)
    -- ^ しばらく待っても取れなければ、何もしない
    }


storeOn :: Files -> FilePath -> Store
storeOn files root =
    Store {
        fetch = attempt . readWhole files . placeOf
        , list = \folder -> attempt do
            left <- if folder == Top then leftovers files root else pure []
            sorted folder (not (null left)) <$> namesIn files (folderAt root folder)
        , exclusively = \act ->
            join <$> attempt do
                makeFolder files root
                maybe (Left InUse) Right <$> locked files (root </> lockName) do
                    prepareFolders files root
                    act (writerOn files root)
        }
    where
        placeOf = place root
        sorted folder left names =
            Listing
                (Set.fromList [p | Just p <- map (pathNamed folder) names])
                [ folderName folder </> n
                | n <- names
                , isNothing (pathNamed folder n)
                , folder /= Top || n `notElem` ours
                ]
                left
        ours = lockName : scratch : map folderName holding


-- | 'Top' のほかの、eyrie が作るフォルダ。
holding :: [Folder]
holding = filter (/= Top) [minBound .. maxBound]


place :: FilePath -> Path -> FilePath
place root path = let (folder, name) = pathWithin path in folderAt root folder </> name


folderAt :: FilePath -> Folder -> FilePath
folderAt root = \case
    Top -> root
    folder -> root </> folderName folder


lockName, scratch :: FilePath
lockName = "lock"
scratch = "tmp"


-- | 書き手が残した一時ファイル。
leftovers :: Files -> FilePath -> IO [FilePath]
leftovers files root =
    filter (\n -> any (isJust . (`pathNamed` n)) [minBound .. maxBound])
        <$> namesIn files (root </> scratch)


{- | 排他の中なので、一時ファイルの持ち主はもういない。

一時ファイルは、名前を付けて同期した後で消す。残っていれば、名前は見えていても同期が済んでいないかもしれない。それを信じて
元のファイルを消すと、電源断で両方を失うので、先に同期する。

コミットが一つもなければ、フォルダの名前そのものも残す。一つでもあれば、済んでいる。
-}
prepareFolders :: Files -> FilePath -> IO ()
prepareFolders files root = do
    traverse_ (makeFolder files . (root </>)) (scratch : map folderName holding)
    left <- leftovers files root
    unless (null left) (traverse_ (syncFolder files . folderAt root) [minBound .. maxBound])
    traverse_ (unlink files . ((root </> scratch) </>)) left
    held <- traverse (namesIn files . folderAt root) holding
    when (all null held) (traverse_ (syncFolder files) [root, takeDirectory root])


writerOn :: Files -> FilePath -> Writer
writerOn files root =
    Writer {
        createNew = \path bytes -> do
            (temporary, wrote) <- draft path bytes
            named <- either (pure . Left) (\() -> attempt (giveName files temporary (place root path))) wrote
            case named of
                Left failure -> Left failure <$ discard temporary
                Right False -> Right AlreadyThere <$ discard temporary
                Right True ->
                    -- 同期できなければ、次の書き手が気付けるように、一時ファイルを残す
                    settle path >>= either (pure . Right . MayVanish) (\() -> Right Created <$ discard temporary)
        , replace = \path bytes -> do
            forgotten <- attempt (forget [path])
            (temporary, wrote) <- either (pure . ("",) . Left) (\() -> draft path bytes) forgotten
            taken <- either (pure . Left) (\() -> attempt (takeOver files temporary (place root path))) wrote
            either (pure . Left) (\() -> settle path) taken
        , jot = \path bytes -> do
            let
                temporary = root </> scratch </> snd (pathWithin path)
            attempt (writeFresh files temporary bytes *> takeOver files temporary (place root path))
        , remove = \paths -> attempt do
            forget paths
            traverse_ (unlink files . place root) paths
            traverse_ (syncFolder files . folderAt root) (Set.fromList (map (fst . pathWithin) paths))
        }
    where
        -- 写しが消えたことを残してから、元を変える
        forget paths = case foldMap copiesOf paths of
            [] -> pure ()
            old -> traverse_ (unlink files . place root) old *> syncFolder files (folderAt root Local)
        draft path bytes = do
            let
                temporary = root </> scratch </> snd (pathWithin path)
            (temporary,) <$> attempt (writeFresh files temporary bytes *> syncFile files temporary)
        -- 消せなくても、次に排他を取ったときに消える
        discard temporary = void (attempt (unlink files temporary))
        settle path = attempt (syncFolder files (folderAt root (fst (pathWithin path))))


attempt :: IO a -> IO (Either StoreFailure a)
attempt = fmap (first failure) . try
    where
        failure :: IOException -> StoreFailure
        failure e
            | isFullError e = Full
            | isPermissionError e = NotPermitted
            | isAlreadyInUseError e = InUse
            | otherwise = Faulty (show e)
