{- | 障害を起こせる、メモリ内のディスク（設計書 4.7）。

ローカルの保存先と同じ手順を、この上で動かす。同期していない書き込みと名前の変更は、電源断で、任意の組み合わせで失われる。
本物のファイルシステムより意地が悪いので、ここで残るものは、順を守る本物でも残る。
-}
module Eyrie.Testing.Disk
    ( Disk
    , emptyDisk
    , filesOf
    , filesIn
    , loseUnsynced
    , damageFile
    , putFile
    , dropFile
    , Mishap (..)
    , Stopped (..)
    , withDisk
    , Ran (..)
    )
where

import Control.Exception (Exception, bracket_, throwIO, try)
import Control.Monad (when)
import Data.ByteString (ByteString)
import Data.Foldable (for_, toList)
import Data.IORef
import Data.IntMap.Strict (IntMap)
import Data.Map.Strict (Map)
import Data.Maybe (isJust)
import Data.Set (Set)
import GHC.IO.Exception (IOErrorType (ResourceExhausted), IOException (..))
import Test.QuickCheck

import Data.ByteString qualified as BS
import Data.IntMap.Strict qualified as IntMap
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Eyrie.Store
import Eyrie.Store.Files


data Content = Content {
    visible :: ByteString
    , durable :: Maybe ByteString
    }


data Change
    = Put Place Int
    | Drop Place
    | Make Room


data Names = Names {
    placed :: Map Place Int
    , rooms :: Set Room
    }


data Disk = Disk {
    contents :: IntMap Content
    , names :: Names
    , keptNames :: Names
    , unsynced :: [Change]
    -- ^ 古い順
    }


-- | 記録を置く前の、空のディスク。
emptyDisk :: Disk
emptyDisk = Disk IntMap.empty none none []
    where
        none = Names Map.empty Set.empty


-- | いま見えるファイルと中身。
filesOf :: Disk -> Map Place ByteString
filesOf disk = Map.mapMaybe (\i -> visible <$> IntMap.lookup i (contents disk)) (placed (names disk))


filesIn :: Folder -> Disk -> [Place]
filesIn folder disk = [place | place <- Map.keys (filesOf disk), room place == Within folder]


-- | 電源断の後のディスクの一つ。
loseUnsynced :: Disk -> Gen Disk
loseUnsynced disk = do
    kept <- traverse (\one -> (one,) <$> arbitrary) (unsynced disk)
    survived <- traverse survive (contents disk)
    let
        applied = foldl' (flip apply) (keptNames disk) [one | (one, True) <- kept]
        -- 保存先のフォルダが消えれば、中もすべて消える
        standing = if Set.member (Within Top) (rooms applied) then rooms applied else Set.empty
        left =
            Names (Map.filterWithKey (\place _ -> Set.member (room place) standing) (placed applied)) standing
    pure (Disk survived left left [])
    where
        survive content = case durable content of
            Just bytes | bytes == visible content -> pure content
            older -> do
                cut <- chooseInt (0, BS.length (visible content))
                bytes <- elements ([visible content, BS.take cut (visible content), ""] <> foldMap pure older)
                pure (Content bytes (Just bytes))


apply :: Change -> Names -> Names
apply change at = case change of
    Put place i -> at {placed = Map.insert place i (placed at)}
    Drop place -> at {placed = Map.delete place (placed at)}
    Make new -> at {rooms = Set.insert new (rooms at)}


-- | 媒体の故障：一つのファイルの中身を変える。
damageFile :: Place -> (ByteString -> ByteString) -> Disk -> Disk
damageFile place spoil disk = maybe disk (\bytes -> putFile place (spoil bytes) disk) (Map.lookup place (filesOf disk))


-- | よそから、ファイルを置く。
putFile :: Place -> ByteString -> Disk -> Disk
putFile place bytes disk =
    disk {
        contents = IntMap.insert new (Content bytes (Just bytes)) (contents disk)
        , names = put (names disk)
        , keptNames = put (keptNames disk)
        }
    where
        put at = foldl' (flip apply) at [Make (Within Top), Make (room place), Put place new]
        new = fresh disk


-- | よそから、ファイルを消す。
dropFile :: Place -> Disk -> Disk
dropFile place disk = disk {names = apply (Drop place) (names disk), keptNames = apply (Drop place) (keptNames disk)}


fresh :: Disk -> Int
fresh = maybe 0 ((+ 1) . fst) . IntMap.lookupMax . contents


-- | 何番目の操作で、何が起きるか。止まった後は、どの操作もできない。
data Mishap
    = NoMishap
    | StopBefore Int
    | StopAfter Int
    | -- | この一度だけ失敗する。容量が足りない
      FullAt Int
    | FaultAt Int
    | -- | 媒体が、書いたものと違う中身を黙って残す
      SpoilAt Int
    deriving stock (Eq, Show)


-- | プロセスが止まった。
data Stopped = Stopped
    deriving stock (Eq, Show)


instance Exception Stopped


data Ran a = Ran {
    answer :: Either Stopped a
    , leaves :: Disk
    , operations :: Int
    }


data World = World {
    disk :: Disk
    , count :: Int
    , dead :: Bool
    , held :: Bool
    }


-- | ディスクの上の保存先で動かし、その後のディスクを返す。
withDisk :: Mishap -> Disk -> (Store -> IO a) -> IO (Ran a)
withDisk mishap start act = do
    world <- newIORef (World start 0 False False)
    answer <- try (act (storeOn (simulated mishap world)))
    end <- readIORef world
    pure (Ran answer (disk end) (count end))


simulated :: Mishap -> IORef World -> Files
simulated mishap world =
    Files {
        readWhole = \path -> operation (\d -> (d, Map.lookup path (filesOf d)))
        , namesIn = \inside -> operation \d ->
            ( d
            , [fileName p | p <- Map.keys (placed (names d)), room p == inside]
                <> [roomName r | inside == Within Top, r <- toList (rooms (names d)), r /= Within Top]
            )
        , writeFresh = \path bytes -> do
            half bytes path
            spoilt <- (\w -> mishap == SpoilAt (count w)) <$> readIORef world
            operation (\d -> (written path (if spoilt then BS.map (+ 1) bytes else bytes) d, ()))
        , syncFile = \path -> operation \d ->
            ( maybe
                d
                (\i -> d {contents = IntMap.adjust (\c -> c {durable = Just (visible c)}) i (contents d)})
                (fileAt path d)
            , ()
            )
        , giveName = \from to -> operation \d -> case fileAt from d of
            Just i | Map.notMember to (placed (names d)) -> (changed (Put to i) d, True)
            _ -> (d, False)
        , takeOver = \from to -> operation \d ->
            (maybe d (\i -> changed (Drop from) (changed (Put to i) d)) (fileAt from d), ())
        , unlink = \path -> operation \d -> (if isJust (fileAt path d) then changed (Drop path) d else d, ())
        , makeRoom = \new -> operation \d ->
            (if Set.member new (rooms (names d)) then d else changed (Make new) d, ())
        , syncRoom = \inside -> operation (synced (directlyIn inside))
        , syncAbove = operation $ synced \case
            Make (Within Top) -> True
            _ -> False
        , locked = \_ act -> do
            busy <- held <$> readIORef world
            if busy
                then pure Nothing
                else Just <$> bracket_ (holding True) (holding False) act
        }
    where
        holding h = modifyIORef' world \w -> w {held = h}
        fileAt place d = Map.lookup place (placed (names d))
        directlyIn inside = \case
            Put place _ -> room place == inside
            Drop place -> room place == inside
            Make new -> inside == Within Top && new /= Within Top
        synced chosen d =
            ( d {
                keptNames = foldl' (flip apply) (keptNames d) (filter chosen (unsynced d))
                , unsynced = filter (not . chosen) (unsynced d)
                }
            , ()
            )

        -- 書いている途中で止まれば、半分だけ残る
        half bytes path = do
            w <- readIORef world
            when (mishap == StopBefore (count w) && not (dead w)) $
                writeIORef world w {disk = written path (BS.take (BS.length bytes `div` 2) bytes) (disk w)}

        operation :: (Disk -> (Disk, b)) -> IO b
        operation step = do
            w <- readIORef world
            let
                n = count w
                failing kind text = writeIORef world w {count = n + 1} *> throwIO (IOError Nothing kind "disk" text Nothing Nothing)
                (d, result) = step (disk w)
            when (dead w) (throwIO Stopped)
            for_ [() | mishap == StopBefore n] \_ -> writeIORef world w {dead = True} *> throwIO Stopped
            for_ [() | mishap == FullAt n] \_ -> failing ResourceExhausted "full"
            for_ [() | mishap == FaultAt n] \_ -> failing (ioe_type (userError "")) "broken"
            writeIORef world w {disk = d, count = n + 1, dead = mishap == StopAfter n}
            when (mishap == StopAfter n) (throwIO Stopped)
            pure result


changed :: Change -> Disk -> Disk
changed c d = d {names = apply c (names d), unsynced = unsynced d <> [c]}


written :: Place -> ByteString -> Disk -> Disk
written path bytes d =
    changed
        (Put path new)
        d {contents = IntMap.insert new (Content bytes Nothing) (contents d)}
    where
        new = fresh d
