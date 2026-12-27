{- | 障害を起こせる、メモリ内のディスク（設計書 4.7）。

ローカルの保存先と同じ手順を、この上で動かす。同期していない書き込みと名前の変更は、電源断で、任意の組み合わせで失われる。
本物のファイルシステムより意地が悪いので、ここで残るものは、順を守る本物でも残る。
-}
module Eyrie.Testing.Disk
    ( Disk
    , emptyDisk
    , filesOf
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
import Data.Foldable (for_)
import Data.IORef
import Data.IntMap.Strict (IntMap)
import Data.Map.Strict (Map)
import Data.Maybe (isJust)
import GHC.IO.Exception (IOErrorType (ResourceExhausted), IOException (..))
import System.FilePath (isPathSeparator, takeDirectory, takeFileName)
import Test.QuickCheck

import Data.ByteString qualified as BS
import Data.IntMap.Strict qualified as IntMap
import Data.Map.Strict qualified as Map

import Eyrie.Store
import Eyrie.Store.Files


data Node = FolderNode | FileNode Int
    deriving stock (Eq, Show)


data Content = Content {
    visible :: ByteString
    , durable :: Maybe ByteString
    }


data Change
    = Put FilePath Node
    | Drop FilePath


data Disk = Disk {
    contents :: IntMap Content
    , names :: Map FilePath Node
    , keptNames :: Map FilePath Node
    , unsynced :: [Change]
    -- ^ 古い順
    }


-- | 記録を置く前の、空のディスク。
emptyDisk :: Disk
emptyDisk = Disk IntMap.empty root root []
    where
        root = Map.singleton "." FolderNode


-- | いま見えるファイルと中身。名前の区切りは、どの OS でも @/@。
filesOf :: Disk -> Map FilePath ByteString
filesOf disk = Map.mapMaybe look (names disk)
    where
        look = \case
            FileNode i -> visible <$> IntMap.lookup i (contents disk)
            FolderNode -> Nothing


-- | 電源断の後のディスクの一つ。
loseUnsynced :: Disk -> Gen Disk
loseUnsynced disk = do
    kept <- traverse (\one -> (one,) <$> arbitrary) (unsynced disk)
    survived <- traverse survive (contents disk)
    let
        applied = foldl' (flip apply) (keptNames disk) [one | (one, True) <- kept]
        rooted path =
            path == "."
                || (Map.lookup (takeDirectory path) applied == Just FolderNode && rooted (takeDirectory path))
        left = Map.filterWithKey (\path _ -> rooted path) applied
    pure (Disk survived left left [])
    where
        survive content = case durable content of
            Just bytes | bytes == visible content -> pure content
            older -> do
                cut <- chooseInt (0, BS.length (visible content))
                bytes <- elements ([visible content, BS.take cut (visible content), ""] <> foldMap pure older)
                pure (Content bytes (Just bytes))


apply :: Change -> Map FilePath Node -> Map FilePath Node
apply = \case
    Put path node -> Map.insert path node
    Drop path -> Map.delete path


-- | 媒体の故障：一つのファイルの中身を変える。
damageFile :: FilePath -> (ByteString -> ByteString) -> Disk -> Disk
damageFile path spoil disk = maybe disk (\bytes -> putFile path (spoil bytes) disk) (Map.lookup (named path) (filesOf disk))


-- | どの OS の区切りで渡されても、同じ名前で持つ。
named :: FilePath -> FilePath
named = map (\c -> if isPathSeparator c then '/' else c)


-- | どの操作にも、区切りをそろえた名前を渡す。
namedFiles :: Files -> Files
namedFiles files =
    Files {
        readWhole = readWhole files . named
        , namesIn = namesIn files . named
        , writeFresh = writeFresh files . named
        , syncFile = syncFile files . named
        , giveName = \from to -> giveName files (named from) (named to)
        , takeOver = \from to -> takeOver files (named from) (named to)
        , unlink = unlink files . named
        , makeFolder = makeFolder files . named
        , syncFolder = syncFolder files . named
        , locked = locked files . named
        }


-- | よそから、ファイルを置く。
putFile :: FilePath -> ByteString -> Disk -> Disk
putFile path' bytes disk =
    disk {
        contents = IntMap.insert new (Content bytes (Just bytes)) (contents disk)
        , names = placed (names disk)
        , keptNames = placed (keptNames disk)
        }
    where
        path = named path'
        placed =
            Map.insert path (FileNode new)
                . Map.union (Map.fromList [(folder, FolderNode) | folder <- above path])
        above p = let up = takeDirectory p in if up == "." then [] else up : above up
        new = fresh disk


-- | よそから、ファイルを消す。
dropFile :: FilePath -> Disk -> Disk
dropFile path disk =
    disk {
        names = Map.delete (named path) (names disk)
        , keptNames = Map.delete (named path) (keptNames disk)
        }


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
    answer <- try (act (storeOn (namedFiles (simulated mishap world)) "book"))
    end <- readIORef world
    pure (Ran answer (disk end) (count end))


simulated :: Mishap -> IORef World -> Files
simulated mishap world =
    Files {
        readWhole = \path -> operation (\d -> (d, Map.lookup path (filesOf d)))
        , namesIn = \folder ->
            operation \d -> (d, [takeFileName p | p <- Map.keys (names d), p /= ".", takeDirectory p == folder])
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
            Just i | Map.notMember to (names d) -> (changed (Put to (FileNode i)) d, True)
            _ -> (d, False)
        , takeOver = \from to -> operation \d ->
            (maybe d (\i -> changed (Drop from) (changed (Put to (FileNode i)) d)) (fileAt from d), ())
        , unlink = \path -> operation \d -> (if isJust (fileAt path d) then changed (Drop path) d else d, ())
        , makeFolder = \path -> operation \d ->
            (if Map.member path (names d) then d else changed (Put path FolderNode) d, ())
        , syncFolder = \folder -> operation \d ->
            ( d {
                keptNames = foldl' (flip apply) (keptNames d) (filter (directlyIn folder) (unsynced d))
                , unsynced = filter (not . directlyIn folder) (unsynced d)
                }
            , ()
            )
        , locked = \_ act -> do
            busy <- held <$> readIORef world
            if busy
                then pure Nothing
                else Just <$> bracket_ (holding True) (holding False) act
        }
    where
        holding h = modifyIORef' world \w -> w {held = h}
        fileAt path d = case Map.lookup path (names d) of
            Just (FileNode i) -> Just i
            _ -> Nothing
        directlyIn folder = \case
            Put path _ -> takeDirectory path == folder
            Drop path -> takeDirectory path == folder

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


written :: FilePath -> ByteString -> Disk -> Disk
written path bytes d =
    changed
        (Put path (FileNode new))
        d {contents = IntMap.insert new (Content bytes Nothing) (contents d)}
    where
        new = fresh d
