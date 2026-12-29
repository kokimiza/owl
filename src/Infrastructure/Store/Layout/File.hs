{-# LANGUAGE CPP #-}

-- | 原子的で永続的な書込と、まとめ読み（設計書 9.5.1）。
module Infrastructure.Store.Layout.File
    ( writeDurably
    , leftovers
    , readStrict
    , readAllResults
    , overAll
    , syncFile
    , syncTree
    , renameDirectoryDurably
    , renameDurably
    , syncDirectory
    )
where

import Control.Concurrent (forkIO, killThread)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Control.Exception
    ( IOException
    , SomeException
    , evaluate
    , mask
    , onException
    , throwIO
    , try
    )
import Control.Monad (filterM, (>=>))
import Data.ByteString (ByteString)
import Data.Foldable (traverse_)
import Data.List (sort, transpose)
import Data.Traversable (for)
import System.Directory
    ( createDirectoryIfMissing
    , doesDirectoryExist
    , listDirectory
    )
import System.FilePath (takeDirectory, takeFileName, (</>))

import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS


#if defined(mingw32_HOST_OS)
import Control.Concurrent (threadDelay)
import Control.Exception (tryJust)
import Control.Monad (guard)
import Data.Bits ((.|.))
import System.IO.Error (isPermissionError)
import System.IO (IOMode (ReadWriteMode), withBinaryFile)
import System.Win32.File (MoveFileFlag, flushFileBuffers, moveFileEx)
import System.Win32.Types (withHandleToHANDLE)
#else
import Control.Exception (bracket)
import System.Directory (doesFileExist, renameDirectory, renameFile)
import System.Posix.IO (OpenMode (ReadOnly, WriteOnly), closeFd, defaultFileFlags, openFd)
import System.Posix.Unistd (fileSynchronise)
#endif

import Infrastructure.Store.Layout.Path


{- | @.owl/tmp/@ に書いてディスクへ同期し、@final@ へ名前を変える（同じボリューム内の原子的な置換）。
名前の変更も永続化する。@replace@ が偽なら、既にある @final@ を置き換えない（失敗する）。
-}
writeDurably :: FilePath -> Bool -> FilePath -> LBS.ByteString -> IO ()
writeDurably root replace final bytes = do
    createDirectoryIfMissing True (tmpDir root)
    LBS.writeFile temporary bytes
    syncFile temporary
    created <- missingDirectories (takeDirectory final)
    createDirectoryIfMissing True (takeDirectory final)
    renameDurably replace temporary final
    -- 作ったフォルダの名前も、親のフォルダに永続化する
    traverse_ (syncDirectory . takeDirectory) created
    where
        temporary = tmpDir root </> takeFileName final


-- | 中断した書込の一時ファイル（存在しない扱い。利用者が確認して削除する。自動では削除しない）。
leftovers :: FilePath -> IO [FilePath]
leftovers root = do
    exists <- doesDirectoryExist (tmpDir root)
    if exists then sort . map (tmpDir root </>) <$> listDirectory (tmpDir root) else pure []


-- | 厳格に読む（遅延読込はファイルを開いたままにし、Windows では名前の変更・削除を妨げる）。
readStrict :: FilePath -> IO ByteString
readStrict = BS.readFile


{- | 複数のファイルを同時に読む（結果は @paths@ の順）。帳簿の読込は全オブジェクトのファイルを読み、ファイルを開くときの
待ち時間が大半を占める（Windows ではとくに大きい）ので、同時に読んで待ち時間を重ねる（設計書 12.4）。
ファイルごとの IO の失敗は、そのファイルの結果として返す（どのファイルが読めないかを呼び出し側が判断する）。
-}
readAllResults :: [FilePath] -> IO [Either IOException ByteString]
readAllResults = overAll (try @IOException . readStrict)


{- | それぞれに @action@ を、いくつかのスレッドで同時に行う（結果は元の順で、WHNF まで評価してある）。
例外は、すべてのスレッドが終わるのを待ってから、最も前の組のものをそのまま投げる。
呼び出し側が中断されたとき（非同期例外）は、ほかのスレッドを止める。
ponytail: スレッドの数は固定。記憶装置や CPU ごとに最適な数が違うと分かったら、測って決める。
-}
overAll :: (a -> IO b) -> [a] -> IO [b]
overAll action items = mask \restore -> do
    workers <- for groups \group -> do
        done <- newEmptyMVar
        worker <-
            forkIO (try @SomeException (restore (traverse (action >=> evaluate) group)) >>= putMVar done)
        pure (worker, done)
    results <-
        restore (traverse (takeMVar . snd) workers) `onException` traverse_ (killThread . fst) workers
    chunks <- either throwIO pure (sequenceA results)
    -- 第 k 組は k 番目・k + n 番目……を持つので、組を転置して元の順に戻す
    pure (concat (transpose chunks))
    where
        threads = 16
        groups = [[item | (i, item) <- zip [0 :: Int ..] items, i `mod` threads == k] | k <- [0 .. threads - 1]]


-- * ディスクへの同期


-- | 書き込んだファイルをディスクへ同期する。
syncFile :: FilePath -> IO ()
#if defined(mingw32_HOST_OS)
syncFile path = withBinaryFile path ReadWriteMode \h -> withHandleToHANDLE h flushFileBuffers
#else
syncFile path = bracket (openFd path WriteOnly defaultFileFlags) closeFd fileSynchronise
#endif


{- | 名前を変え、その変更を電源断の後にも残るようにする。
POSIX では名前の変更は親のフォルダの項目なので、変更の後に親のフォルダを同期する（POSIX の名前の変更は常に置き換える。
置き換えない書込は、呼び出す側が先に存在を確かめる）。Windows では書き込みを待つ指定（@MOVEFILE_WRITE_THROUGH@）で移す。
-}
renameDurably :: Bool -> FilePath -> FilePath -> IO ()
#if defined(mingw32_HOST_OS)
renameDurably replace from to =
    retryingWhileRead
        (moveFileEx from (Just to) (if replace then moveFileWriteThrough .|. moveFileReplaceExisting else moveFileWriteThrough))
#else
renameDurably replace from to = do
    exists <- doesFileExist to
    if exists && not replace
        then ioError (userError ("already exists: " <> to))
        else renameFile from to >> syncDirectory (takeDirectory to)
#endif


{- | フォルダの下のすべてのファイルとフォルダをディスクへ同期する。自分で作ったばかりの、リンクを含まない木に使う
（名前を変えて確定する前に呼ぶ）。
-}
syncTree :: FilePath -> IO ()
syncTree dir = do
    entries <- map (dir </>) <$> listDirectory dir
    nested <- filterM doesDirectoryExist entries
    traverse_ syncTree nested
    _ <- overAll syncFile (filter (`notElem` nested) entries)
    syncDirectory dir


-- | フォルダの名前を変え、その変更を電源断の後にも残るようにする。@to@ が既にあれば置き換えない。
renameDirectoryDurably :: FilePath -> FilePath -> IO ()
#if defined(mingw32_HOST_OS)
renameDirectoryDurably from to = retryingWhileRead (moveFileEx from (Just to) moveFileWriteThrough)
#else
renameDirectoryDurably from to = renameDirectory from to >> syncDirectory (takeDirectory to)
#endif


-- | フォルダの項目（名前の作成・変更）をディスクへ同期する。Windows では 'renameDurably' が担うので何もしない。
syncDirectory :: FilePath -> IO ()
#if defined(mingw32_HOST_OS)
syncDirectory _ = pure ()
#else
syncDirectory dir = bracket (openFd dir ReadOnly defaultFileFlags) closeFd fileSynchronise
#endif

#if defined(mingw32_HOST_OS)
-- | @MOVEFILE_WRITE_THROUGH@・@MOVEFILE_REPLACE_EXISTING@（Win32 の MoveFileExW。Win32 パッケージは公開していない）。
moveFileWriteThrough, moveFileReplaceExisting :: MoveFileFlag
moveFileWriteThrough = 0x8
moveFileReplaceExisting = 0x1
#endif


-- | まだないフォルダ（浅い順）。作った後に、それぞれの親を同期するために使う。
missingDirectories :: FilePath -> IO [FilePath]
missingDirectories dir = do
    exists <- doesDirectoryExist dir
    if exists || takeDirectory dir == dir
        then pure []
        else (<> [dir]) <$> missingDirectories (takeDirectory dir)

#if defined(mingw32_HOST_OS)
{- | 置き換え先を読んでいる間は、Windows では名前を変えられない（Access is denied）。
見張りが短く読むだけでも当たるので、上限を決めて短くやり直す。読む側が開いたままなら、
上限で失敗をそのまま返す。
-}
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
#endif
