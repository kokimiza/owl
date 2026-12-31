{- | 規模 S の性能の測定（設計書 12.4、NFR-PRF-006）。

合成した帳簿（確定仕訳 10,000 件）を一時フォルダの正本に作り、コマンドと同じ入口
（'runMaintenance'）で @owl status@・@owl trace@・@owl report finalize bs@・@owl check@ を測る。
ウォームアップ 1 回の後、5 回の中央値。

測るのは**このプロセスの中で**入口を呼んだ時間で、プロセスの起動・終了は含まない。ウォームアップの後なので、
OS のファイルキャッシュも温まっている。@without copies@ は検証済みの写しだけを消してから測った時間で、
OS のキャッシュが冷えた状態でも、プロセスの起動からの時間でもない。

鍵は 'fileKeyStore'（ファイル）から読むので、OS の資格情報ストアの時間は含まない。代わりにコマンドごとの
鍵の読込の回数を示す（その回数 × 資格情報ストアの 1 回の時間が、実際の起動で足される）。

使い方：@cabal bench owl-scale@（@just scale@）。件数は第 1 引数で変えられる（既定 10000）。
第 2 引数にフォルダを渡すと、そこに帳簿を残し、次からは生成せずにそれを測る。
ponytail: 合成データは仕入（固定資産の計上）だけ。消込・証憑・資源の混在は、偏りが測定に効くと分かったら足す。
-}
module Main (main) where

import Control.Exception (evaluate)
import Control.Monad (foldM, when)
import Data.Foldable (for_, traverse_)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef, writeIORef)
import Data.List (sort)
import Data.Maybe (fromMaybe)
import Data.Time.Calendar (addDays, fromGregorian)
import GHC.Clock (getMonotonicTime)
import GHC.Stats (getRTSStats, getRTSStatsEnabled, max_mem_in_use_bytes)
import System.Directory
    ( copyFile
    , createDirectoryIfMissing
    , doesDirectoryExist
    , doesFileExist
    , listDirectory
    , removeDirectoryRecursive
    , removeFile
    )
import System.Environment (getArgs)
import System.FilePath ((</>))
import System.Info (os)
import Text.Printf (printf)
import Text.Read (readMaybe)

import Data.ByteArray qualified as BA
import Data.ByteString qualified as BS
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Steady.Utf8 qualified as Utf8

import Application.Command.Book.CreateBook (createBook)
import Application.Command.Transaction.RecordTransaction (recordTransaction)
import Application.Port.Transaction.RecordTransaction
    ( RecordTransactionRequest (..)
    , RecordTransactionResponse (..)
    )
import Domain.Shared.Actor (declaredUser)
import Infrastructure.Crypto.KeyStore (KeyStore (..))
import Infrastructure.OpenBook
import Infrastructure.OpenBook.Session.Lineage (recordFolder)
import Infrastructure.Store.AttestationCache (attestationCachePath)
import Infrastructure.Store.Layout (objectsDir)
import Infrastructure.Store.Pack (packCapacity, packFiles, packLoose)
import Interface.Cli (Invocation, parseInvocation, usualSubject)
import Interface.Maintenance (runMaintenance)
import Support.AppFixtures (createRequest, purchase)
import Support.Store (testPeer)
import Support.TempDir (withTempDir)


main :: IO ()
main = do
    args <- getArgs
    let
        count = fromMaybe 10000 (readMaybe =<< safeHead args)
    -- 第 2 引数のフォルダに帳簿を残し、次からはそれを使う（生成に時間がかかるため）
    case drop 1 args of
        [dir, "once"] -> measureIn True count dir
        dir : _ -> measureIn False count dir
        [] -> withTempDir (measureIn False count)
    where
        safeHead = \case
            x : _ -> Just x
            [] -> Nothing


{- | @once@ なら各コマンドを 1 回ずつ実行するだけにする（プロファイルを取るとき。@+RTS -p@）。
測定は生成した帳簿の複製で行う。@report finalize@ は報告書を記録して帳簿を大きくするので、1 回ごとに
報告書を記録する前の作業用の複製から複製し直す（複製の時間は測らない）。
-}
measureIn :: Bool -> Int -> FilePath -> IO ()
measureIn once count dir = do
    keyReads <- newIORef 0
    let
        root = dir </> "book"
        entryFile = dir </> "entry"
        keys = counting keyReads (fileKeyStore (dir </> "keys"))
    kept <- doesFileExist entryFile
    entry <-
        if kept
            then T.strip . Utf8.decodeUtf8 <$> BS.readFile entryFile
            else do
                createDirectoryIfMissing True root
                (generated, entry) <- timedOnce (generate keys root count)
                printf "generated %d posted entries in %.1f s\n" count generated
                BS.writeFile entryFile (TE.encodeUtf8 entry)
                pure entry
    withTempDir \work -> do
        let
            copy = work </> "book"
            fresh = work </> "fresh"
            invoke book args = either (fail . show) pure (parseInvocation (args <> ["--book", book]))
            {- 報告書を記録する前の帳簿の複製を作り直す。複製元は作業用の複製（ほかの計測で検証の証明が今の形式で
            書かれている）。生成した帳簿は古い形式のキャッシュを持ちうるので、そこから複製すると毎回全件を再生してしまう -}
            renew = do
                exists <- doesDirectoryExist fresh
                when exists (removeDirectoryRecursive fresh)
                copyTree copy fresh
        copyTree root copy
        -- 残してある帳簿がばらのファイルのままなら、書込の後と同じ形にまとめる（9.5.4）
        recorded <- doesDirectoryExist (recordFolder copy)
        when (not recorded) (packLoose packCapacity copy >> pure ())
        status <- invoke copy ["status"]
        trace <- invoke copy ["trace", T.unpack entry]
        check <- invoke copy ["check"]
        finalize <- invoke fresh ["report", "finalize", "bs", "--as-of", "2027-12-31"]
        if once
            then renew *> traverse_ (run keys) [status, trace, check, finalize]
            else measureAll (Measure keys keyReads count) copy renew status trace finalize check


-- | 測定に使う鍵の置き場・その読込の回数・帳簿の件数。
data Measure = Measure KeyStore (IORef Int) Int


-- | 鍵の置き場の読込を数える。
counting :: IORef Int -> KeyStore -> KeyStore
counting keyReads store =
    store {
        fetchSecret = \name -> atomicModifyIORef' keyReads (\n -> (n + 1, ())) *> fetchSecret store name
        }


-- | フォルダを中身ごと複製する。
copyTree :: FilePath -> FilePath -> IO ()
copyTree from to = do
    createDirectoryIfMissing True to
    names <- listDirectory from
    for_ names \name -> do
        folder <- doesDirectoryExist (from </> name)
        if folder then copyTree (from </> name) (to </> name) else copyFile (from </> name) (to </> name)


measureAll
    :: Measure -> FilePath -> IO () -> Invocation -> Invocation -> Invocation -> Invocation -> IO ()
measureAll (Measure keys keyReads count) root renew status trace finalize check = do
    -- 基準：オブジェクトのファイルを読むだけの時間（OS のファイル IO の負担）。Windows の目標はこれを足したもの（12.4）
    base <- baseline "read the object files" (readObjects root)
    when (os == "mingw32" && base > 1.5 * referenceBaseline count) $
        printf
            "%-28s slower than the base machine (%.2f s); targets add at most that\n"
            ("" :: String)
            (referenceBaseline count)
    let
        allowance = windowsAllowance count base
        warm name target action = do
            writeIORef keyReads 0
            warmFor name (target + allowance) (pure ()) action
            readIORef keyReads >>= \n -> printf "%-28s %8d key reads in 6 runs\n" ("" :: String) n
    -- 内訳：帳簿を開くだけの時間（各コマンドの時間のうち、読込の分）
    warm
        "open the book"
        3
        (() <$ (openBook keys testPeer (declaredUser "owner") root >>= either (fail . show) pure))
    warm "owl status" 3 (run keys status)
    warm "owl trace" 2 (run keys trace)
    warm "owl check" 15 (run keys check)
    withoutCopies root (run keys status)
    -- 1 回ごとに報告書を記録する前の複製から複製し直す（確定するたびに報告書が記録され、帳簿が大きくなるため）
    writeIORef keyReads 0
    warmFor "owl report finalize bs" (5 + allowance) renew (run keys finalize)
    readIORef keyReads >>= \n -> printf "%-28s %8d key reads in 6 runs\n" ("" :: String) n
    enabled <- getRTSStatsEnabled
    when enabled $ do
        stats <- getRTSStats
        printf "max memory in use: %d MiB\n" (max_mem_in_use_bytes stats `div` (1024 * 1024))


run :: KeyStore -> Invocation -> IO ()
run keys invocation = () <$ runMaintenance mempty usualSubject keys testPeer invocation


{- | 鍵をフォルダのファイルに置く置き場。帳簿を残し、別のプロセスで測るため（メモリ上の置き場は
プロセスとともに消える）。鍵を平文でファイルに書くので、合成した帳簿の測定にだけ使う。
-}
fileKeyStore :: FilePath -> KeyStore
fileKeyStore dir =
    KeyStore {
        fetchSecret = \name -> do
            exists <- doesFileExist (file name)
            Right <$> if exists then Just . BA.convert <$> BS.readFile (file name) else pure Nothing
        , storeSecret = \name bytes -> do
            createDirectoryIfMissing True dir
            Right <$> BS.writeFile (file name) (BA.convert bytes)
        }
    where
        file name = dir </> map (\c -> if c == '/' then '_' else c) name


-- | 帳簿を作り、仕入を @count@ 件記録して確定する。最初の仕訳の短縮 ID を返す（追跡の対象）。
generate :: KeyStore -> FilePath -> Int -> IO T.Text
generate keys root count = do
    blank <- openBook keys testPeer (declaredUser "owner") root >>= either (fail . show) pure
    code <- newRecoveryCode
    initial <- prepareBook blank code >>= either (fail . show) pure
    (created, _) <-
        runUseCase initial (\env st -> createBook env st createRequest) >>= either (fail . show) pure
    _ <- drainTimings (openedTiming created)
    started <- getMonotonicTime
    (_, first, _) <- foldM step (created, Nothing, started) [1 .. count]
    maybe (fail "no entry was recorded") pure first
    where
        -- 100 件ごとに、その 100 件にかかった時間と、そのうち保存（'Saving'）にかかった時間を示す
        step (book, first, since) i = do
            let
                request = purchase {rtDate = addDays (toInteger (i `mod` 365)) (fromGregorian 2027 1 1)}
            (next, response) <-
                runUseCase book (\env st -> recordTransaction env st request) >>= either (fail . show) pure
            now <-
                if i `mod` 100 == 0
                    then do
                        spent <- drainTimings (openedTiming next)
                        now <- getMonotonicTime
                        printf
                            "  %d: %.2f s (saving %.2f s)\n"
                            i
                            (now - since)
                            (sum [fromIntegral n / 1e9 :: Double | (Saving, Elapsed n) <- spent])
                        pure now
                    else pure since
            pure (next, maybe (Just (responseEntry response)) Just first, now)


{- | Windows の目標に足す時間（12.4）：基準時間。ただし基準機の基準時間（10,000 件で 8.35 秒、件数に比例）を
上限とする。遅いディスクでは基準時間が伸び、それをそのまま足すと目標がいくらでも緩むため。上限を超えたら知らせる。
Windows 以外では足さない。
-}
windowsAllowance :: Int -> Double -> Double
windowsAllowance count base
    | os == "mingw32" = min base (referenceBaseline count)
    | otherwise = 0


-- | 基準機の基準時間（Windows 11、10,000 件で 8.35 秒、2026-12-23）を件数に比例させたもの。
referenceBaseline :: Int -> Double
referenceBaseline count = 8.35 * fromIntegral count / 10000


-- | オブジェクトのファイル（ばらのものと Pack）をすべて読む（中身は使わない）。
readObjects :: FilePath -> IO ()
readObjects root = do
    let
        record = recordFolder root
        readOne file = BS.readFile file >>= evaluate . BS.length
        readFolder dir = listDirectory dir >>= traverse_ (readOne . (dir </>))
    recorded <- doesDirectoryExist record
    if recorded
        then for_ ["commits", "packs"] \folder -> do
            let
                dir = record </> folder
            exists <- doesDirectoryExist dir
            when exists (readFolder dir)
        else do
            shards <- listDirectory (objectsDir root)
            packFiles root >>= traverse_ readOne
            for_ shards (readFolder . (objectsDir root </>))


-- | 目標のない基準の時間：ウォームアップ 1 回の後、5 回の中央値。
baseline :: String -> IO () -> IO Double
baseline name action = do
    action
    times <- traverse (const (timedOnce action)) [1 :: Int .. 5]
    let
        elapsed = median (map fst times)
    printf "%-28s %8.2f s\n" name elapsed
    pure elapsed


-- | ウォームアップ 1 回の後、5 回の中央値を目標と並べて示す。@prepare@ は毎回の前に行い、測らない。
warmFor :: String -> Double -> IO () -> IO () -> IO ()
warmFor name target prepare action = do
    prepare *> action
    times <- traverse (const (prepare *> timedOnce action)) [1 :: Int .. 5]
    report name target (median (map fst times))


{- | 検証の証明（9.13.1）を消してから一度だけ測る（キャッシュの作り直しを含む）。OS のファイルキャッシュは
温まったまま、プロセスの起動も含まない。
-}
withoutCopies :: FilePath -> IO () -> IO ()
withoutCopies root action = do
    let
        record = recordFolder root
    recorded <- doesDirectoryExist record
    if recorded
        then do
            -- 作業用の複製だけを対象にする。正本と位置の証言はそのまま残す。
            let
                local = record </> "local"
            exists <- doesDirectoryExist local
            when exists (removeDirectoryRecursive local)
        else removeFile (attestationCachePath root)
    let
        name = "owl status (without copies)" :: String
    (elapsed, ()) <- timedOnce action
    printf "%-28s %8.2f s\n" name elapsed


report :: String -> Double -> Double -> IO ()
report name target elapsed =
    printf
        "%-28s %8.2f s  (target %.2f s) %s\n"
        name
        elapsed
        target
        (if elapsed <= target then "OK" else "OVER" :: String)


timedOnce :: IO a -> IO (Double, a)
timedOnce action = do
    start <- getMonotonicTime
    a <- action
    end <- getMonotonicTime
    pure (end - start, a)


median :: [Double] -> Double
median xs = case drop (length xs `div` 2) (sort xs) of
    m : _ -> m
    [] -> 0
