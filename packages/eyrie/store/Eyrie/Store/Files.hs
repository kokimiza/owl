{- | ファイルの操作から、保存先を作る（設計書 4.3）。

ローカルのディスクと、試験の模擬のディスクが、同じ手順を通る。操作の順は、電源断の試験がここで確かめる。
-}
module Eyrie.Store.Files
    ( Files (..)
    , storeOn
    , roomName
    )
where

import Control.Exception (IOException, try)
import Control.Monad (join, unless, void, when)
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.Foldable (traverse_)
import Data.Maybe (isJust, isNothing)
import System.IO.Error (isAlreadyInUseError, isFullError, isPermissionError)

import Data.Set qualified as Set

import Eyrie.Store


-- | できなければ 'IOException' を投げる。
data Files = Files {
    readWhole :: Place -> IO (Maybe ByteString)
    , namesIn :: Room -> IO [String]
    -- ^ 部屋がなければ空
    , writeFresh :: Place -> ByteString -> IO ()
    , syncFile :: Place -> IO ()
    , giveName :: Place -> Place -> IO Bool
    -- ^ 既にある名前なら、何もせず偽。元の名前は残ってよい
    , takeOver :: Place -> Place -> IO ()
    -- ^ 既にある名前を、原子的に置き換える
    , unlink :: Place -> IO ()
    -- ^ なければ何もしない
    , makeRoom :: Room -> IO ()
    -- ^ 既にあれば何もしない
    , syncRoom :: Room -> IO ()
    -- ^ その中の名前の変更を、電源断の後にも残す
    , syncAbove :: IO ()
    -- ^ 保存先そのものの名前を、電源断の後にも残す
    , locked :: forall a. Place -> IO a -> IO (Maybe a)
    -- ^ しばらく待っても取れなければ、何もしない
    }


storeOn :: Files -> Store
storeOn files =
    Store {
        fetch = attempt . readWhole files . placeOf
        , list = \folder -> attempt do
            left <- if folder == Top then leftovers files else pure []
            sorted folder (not (null left)) <$> namesIn files (Within folder)
        , exclusively = \act ->
            join <$> attempt do
                makeRoom files (Within Top)
                maybe (Left InUse) Right <$> locked files (placeIn Top lockName) do
                    prepareRooms files
                    act (writerOn files)
        }
    where
        sorted folder left names =
            Listing
                (Set.fromList [p | Just p <- map (pathNamed folder) names])
                [ placeIn folder n
                | n <- names
                , isNothing (pathNamed folder n)
                , folder /= Top || n `notElem` ours
                ]
                left
        ours = lockName : roomName Scratch : map folderName holding


-- | 'Top' のほかの、eyrie が作るフォルダ。
holding :: [Folder]
holding = filter (/= Top) [minBound .. maxBound]


-- | 保存先のフォルダの中での、部屋の名前。
roomName :: Room -> String
roomName = \case
    Within folder -> folderName folder
    Scratch -> "tmp"


lockName :: String
lockName = "lock"


-- | 書き手が残した一時ファイル。
leftovers :: Files -> IO [Place]
leftovers files =
    map (Place Scratch) . filter (\n -> any (isJust . (`pathNamed` n)) [minBound .. maxBound])
        <$> namesIn files Scratch


{- | 排他の中なので、一時ファイルの持ち主はもういない。

一時ファイルは、名前を付けて同期した後で消す。残っていれば、名前は見えていても同期が済んでいないかもしれない。それを信じて
元のファイルを消すと、電源断で両方を失うので、先に同期する。

コミットが一つもなければ、フォルダの名前そのものも残す。一つでもあれば、済んでいる。
-}
prepareRooms :: Files -> IO ()
prepareRooms files = do
    traverse_ (makeRoom files) (Scratch : map Within holding)
    left <- leftovers files
    unless (null left) (traverse_ (syncRoom files . Within) [minBound .. maxBound])
    traverse_ (unlink files) left
    held <- traverse (namesIn files . Within) holding
    when (all null held) (syncRoom files (Within Top) *> syncAbove files)


writerOn :: Files -> Writer
writerOn files =
    Writer {
        createNew = \path bytes -> do
            let
                temporary = draftOf path
            wrote <- draft path bytes
            named <- either (pure . Left) (\() -> attempt (giveName files temporary (placeOf path))) wrote
            case named of
                Left failure -> Left failure <$ discard temporary
                Right False -> Right AlreadyThere <$ discard temporary
                Right True ->
                    -- 同期できなければ、次の書き手が気付けるように、一時ファイルを残す
                    settle path >>= either (pure . Right . MayVanish) (\() -> Right Created <$ discard temporary)
        , replace = \path bytes -> do
            forgotten <- attempt (forget [path])
            wrote <- either (pure . Left) (\() -> draft path bytes) forgotten
            taken <- either (pure . Left) (\() -> attempt (takeOver files (draftOf path) (placeOf path))) wrote
            either (pure . Left) (\() -> settle path) taken
        , jot = \path bytes ->
            attempt (writeFresh files (draftOf path) bytes *> takeOver files (draftOf path) (placeOf path))
        , remove = \paths -> attempt do
            forget paths
            traverse_ (unlink files . placeOf) paths
            traverse_ (syncRoom files) (Set.fromList (map (room . placeOf) paths))
        }
    where
        -- 写しが消えたことを残してから、元を変える
        forget paths = case foldMap copiesOf paths of
            [] -> pure ()
            old -> traverse_ (unlink files . placeOf) old *> syncRoom files (Within Local)
        draftOf path = Place Scratch (fileName (placeOf path))
        draft path bytes =
            attempt (writeFresh files (draftOf path) bytes *> syncFile files (draftOf path))
        -- 消せなくても、次に排他を取ったときに消える
        discard temporary = void (attempt (unlink files temporary))
        settle path = attempt (syncRoom files (room (placeOf path)))


attempt :: IO a -> IO (Either StoreFailure a)
attempt = fmap (first failure) . try
    where
        failure :: IOException -> StoreFailure
        failure e
            | isFullError e = Full
            | isPermissionError e = NotPermitted
            | isAlreadyInUseError e = InUse
            | otherwise = Faulty (show e)
