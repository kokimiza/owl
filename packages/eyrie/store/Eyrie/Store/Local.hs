{-# LANGUAGE CApiFFI #-}
{-# LANGUAGE CPP #-}

-- | ローカルのフォルダに置く保存先（設計書 4.3）。
module Eyrie.Store.Local (localStore) where

import Control.Concurrent (threadDelay)
import Control.Exception (bracket, tryJust)
import Control.Monad (guard, unless)
import Data.Functor (void)
import GHC.IO.Handle (LockMode (ExclusiveLock), hTryLock)
import System.Directory (createDirectory, listDirectory, removeFile)
import System.FilePath (takeDirectory, (</>))
import System.IO (Handle, IOMode (ReadWriteMode), hClose, openBinaryFile)
import System.IO.Error
    ( isAlreadyExistsError
    , isAlreadyInUseError
    , isDoesNotExistError
    )

import Data.ByteString qualified as BS


#if defined(mingw32_HOST_OS)
import Control.Exception (throwIO)
import Data.Bits ((.|.))
import System.IO.Error (isPermissionError)
import System.IO (withBinaryFile)
import System.Win32.File (MoveFileFlag, flushFileBuffers, moveFileEx)
import System.Win32.Types (withHandleToHANDLE)
#else
import Control.Exception (bracketOnError)
import System.Directory (renameFile)
import System.Posix.Files (createLink)
import System.Posix.IO (OpenFileFlags (creat, exclusive), fdToHandle, OpenMode (ReadOnly, WriteOnly), closeFd, defaultFileFlags, openFd)
import System.Posix.Types (Fd)
#endif
#if defined(darwin_HOST_OS)
import Foreign.C (CInt (..), throwErrnoIfMinus1_)
#elif !defined(mingw32_HOST_OS)
import System.Posix.Unistd (fileSynchronise)
#endif

import Eyrie.Store
import Eyrie.Store.Files


-- | 親のフォルダは、あらかじめあること。
localStore :: FilePath -> Store
localStore = storeOn . onDisk


-- | ここだけが、保存先の中の場所を、OS のパスに直す。
onDisk :: FilePath -> Files
onDisk root =
    Files {
        readWhole = unlessMissing . BS.readFile . at
        , namesIn = fmap (maybe [] id) . unlessMissing . listDirectory . folderAt
        , writeFresh = writePrivate . at
        , syncFile = flushFile . at
        , giveName = \from to -> nameOnce (at from) (at to)
        , takeOver = \from to -> nameOver (at from) (at to)
        , unlink = void . unlessMissing . removeFile . at
        , makeRoom = void . unlessThere . createDirectory . folderAt
        , syncRoom = flushFolder . folderAt
        , syncAbove = flushFolder (takeDirectory root)
        , locked = \place act ->
            bracket (openLock (at place)) (traverse hClose) (traverse (const act))
        }
    where
        at place = folderAt (room place) </> fileName place
        folderAt = \case
            Within Top -> root
            other -> root </> roomName other


-- 写しも正本も一時ファイルに書いてから名前を移す。作成時から所有者だけに許す。
writePrivate :: FilePath -> BS.ByteString -> IO ()
#if defined(mingw32_HOST_OS)
writePrivate = BS.writeFile
#else
writePrivate path bytes = bracket acquire hClose (\h -> BS.hPut h bytes)
    where
        acquire = bracketOnError (openFd path WriteOnly flags) closeFd fdToHandle
        flags = defaultFileFlags {creat = Just 0o600, exclusive = True}
#endif


unlessMissing :: IO a -> IO (Maybe a)
unlessMissing = fmap (either (const Nothing) Just) . tryJust (guard . isDoesNotExistError)


unlessThere :: IO a -> IO (Maybe a)
unlessThere = fmap (either (const Nothing) Just) . tryJust (guard . isAlreadyExistsError)


{- | OS のロックなので、持ち主のプロセスが終われば外れる。ファイルが残っていることは、使用中を意味しない。
同じプロセスの二つ目の書き手は、GHC が「使用中」として断る。どちらも、短い間は待つ（合わせて 5 秒）。
-}
openLock :: FilePath -> IO (Maybe Handle)
openLock path = go (100 :: Int)
    where
        go left = do
            opened <- tryJust (guard . isAlreadyInUseError) (openBinaryFile path ReadWriteMode)
            held <- either (const (pure Nothing)) holding opened
            case held of
                Nothing | left > 0 -> threadDelay 50_000 *> go (left - 1)
                _ -> pure held
        holding handle = do
            got <- hTryLock handle ExclusiveLock
            unless got (hClose handle)
            pure (handle <$ guard got)

#if defined(mingw32_HOST_OS)

flushFile :: FilePath -> IO ()
flushFile path = withBinaryFile path ReadWriteMode \h -> withHandleToHANDLE h flushFileBuffers


-- | 名前の変更は、書き込みを待つ指定で行うので、フォルダの同期は要らない。
flushFolder :: FilePath -> IO ()
flushFolder _ = pure ()


nameOnce :: FilePath -> FilePath -> IO Bool
nameOnce from to = maybe False (const True) <$> unlessThere (moveFileEx from (Just to) writeThrough)


nameOver :: FilePath -> FilePath -> IO ()
nameOver from to = retryingWhileRead (moveFileEx from (Just to) (writeThrough .|. replaceExisting))


-- | 置き換え先を読んでいる間は、Windows では名前を変えられない。上限を決めて短くやり直す。
retryingWhileRead :: IO () -> IO ()
retryingWhileRead action = go (100 :: Int)
    where
        go left = do
            done <- tryJust (\failure -> failure <$ guard (isPermissionError failure)) action
            case done of
                Right () -> pure ()
                Left failure
                    | left > 0 -> threadDelay 10_000 *> go (left - 1)
                    | otherwise -> throwIO failure


-- | @MOVEFILE_WRITE_THROUGH@ と @MOVEFILE_REPLACE_EXISTING@。Win32 パッケージは公開していない。
writeThrough, replaceExisting :: MoveFileFlag
writeThrough = 0x8
replaceExisting = 0x1

#else

flushFile :: FilePath -> IO ()
flushFile path = flushing path WriteOnly defaultFileFlags


flushFolder :: FilePath -> IO ()
flushFolder path = flushing path ReadOnly defaultFileFlags


flushing :: FilePath -> OpenMode -> OpenFileFlags -> IO ()
flushing path mode flags = bracket (openFd path mode flags) closeFd flush


-- | 名前の変更は既にあるものを黙って置き換えるので、リンクを使う。
nameOnce :: FilePath -> FilePath -> IO Bool
nameOnce from to = maybe False (const True) <$> unlessThere (createLink from to)


nameOver :: FilePath -> FilePath -> IO ()
nameOver = renameFile


flush :: Fd -> IO ()
#if defined(darwin_HOST_OS)
-- macOS の fsync は装置の中の控えを書き出さない。F_FULLFSYNC（51）を使う
flush fd = throwErrnoIfMinus1_ "F_FULLFSYNC" (fcntl (fromIntegral fd) 51 0)


foreign import capi safe "fcntl.h fcntl"
    fcntl :: CInt -> CInt -> CInt -> IO CInt
#else
flush = fileSynchronise
#endif
#endif
