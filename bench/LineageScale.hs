{- | 新しい保存（系譜型データベース）の規模の測定（設計書 12.4）。

合成した帳簿（仕入を件数分、確定した報告 3 件）を一時フォルダに作り、追記 1 件と、
開き直して状態を読む時間・メモリを測る。旧い保存は @owl-scale@ で同じ件数を測って比べる。

使い方：@cabal bench owl-lineage-scale --benchmark-options="100000"@。件数は第 1 引数（既定 10000）。
件数の後に @--retained@ を付けると、照会の代わりに2回開き、2回目だけの割り当て量と保持量を測る。
鍵はメモリ上の置き場に置くので、OS の資格情報ストアの時間は含まない。生成と測定は
同じプロセスの中で行う。
-}
module Main (main) where

import Control.Exception (bracket, evaluate)
import Control.Monad (foldM, when)
import Data.Foldable (toList)
import Data.List (sort)
import Data.List.NonEmpty (NonEmpty (..), nonEmpty)
import Data.Maybe (fromMaybe)
import Data.Time.Calendar (addDays, fromGregorian)
import Eyrie (localStore)
import Foreign.StablePtr (freeStablePtr, newStablePtr)
import GHC.Clock (getMonotonicTime)
import GHC.Stats
    ( allocated_bytes
    , gc
    , gcdetails_live_bytes
    , getRTSStats
    , getRTSStatsEnabled
    , max_live_bytes
    , max_mem_in_use_bytes
    )
import System.Environment (getArgs)
import System.Exit (ExitCode (..))
import System.FilePath (takeDirectory)
import System.IO (BufferMode (LineBuffering), hSetBuffering, stdout)
import System.Mem (performMajorGC)
import Text.Printf (printf)
import Text.Read (readMaybe)

import Data.Text qualified as T

import Application.Command.Env (Committed, committedEvents, committedResponse, committedState)
import Application.Command.Reporting.FinalizeReport (finalizeReport)
import Application.Command.Transaction.RecordTransaction (recordTransaction)
import Application.Port.Reporting.FinalizeReport
    ( FinalizeReportRequest (..)
    , ReportRangeRequest (..)
    )
import Application.Port.Transaction.RecordTransaction (RecordTransactionRequest (..), responseEntry)
import Domain.Book (BookState)
import Domain.Book.Account (Side (..))
import Domain.Reporting (ReportBasis (..), ReportKind (..))
import Domain.Shared.Id (Id (..))
import Infrastructure.Lineage.Chronicle (chronicled, transcript)
import Infrastructure.Lineage.KeyRing (Desk (..))
import Infrastructure.Lineage.Recording (OpenLineage, openLineage, readBook, recordIn)
import Infrastructure.Store.Identity (saveIdentityWithOrganization)
import Interface.Cli (parseInvocation, usualSubject)
import Interface.Maintenance (runMaintenance)
import Support.AppFixtures (envOn, expectCommitted, purchase)
import Support.AppFixtures.Transaction (simpleLine)
import Support.Lineage (Made (..), making, saying)


main :: IO ()
main = do
    hSetBuffering stdout LineBuffering
    args <- getArgs
    let
        count = fromMaybe 10000 (readMaybe =<< safeHead args)
    measureIn count ("--retained" `elem` args)
    where
        safeHead = \case
            x : _ -> Just x
            [] -> Nothing


measureIn :: Int -> Bool -> IO ()
measureIn count retained = making \made -> do
    (generated, (state, held)) <- timed (generating made count)
    printf "generated %d purchases in %.1f s\n" count generated
    memorySoFar "generation"
    (reported, (state', held')) <- timed (foldM (report made) (state, held) (zip [900001 ..] kinds))
    printf "finalized 3 reports in %.1f s\n" reported
    memorySoFar "reports"
    (_, samples) <-
        foldM
            ( \(current, times) n -> do
                (next, sample) <- appendOnce made current n
                pure (next, sample : times)
            )
            ((state', held'), [])
            [1 .. 5 :: Int]
    printf "append one purchase: median %.3f s\n" (median (map fst samples))
    if retained
        then measureRetained made
        else do
            case samples of
                (_, entry) : _ -> measureCommands made entry
                [] -> fail "no sample entry"
            memorySoFar "commands"
            opens <- traverse (const (openOnce made)) [1 .. 5 :: Int]
            printf
                "open: median %.2f s, read: median %.2f s\n"
                (median (map fst opens))
                (median (map snd opens))
            performMajorGC
            memorySoFar "reopens"
    where
        kinds = [TrialBalance, BalanceSheet, IncomeStatement]


-- | 生成を含む累積最大値。処理単独の使用量と混同しないよう、増えた段階を示す。
memorySoFar :: String -> IO ()
memorySoFar stage = do
    enabled <- getRTSStatsEnabled
    when enabled do
        stats <- getRTSStats
        printf
            "cumulative peak after %s: RTS %d MiB, live at major GC %d MiB\n"
            stage
            (max_mem_in_use_bytes stats `div` (1024 * 1024))
            (max_live_bytes stats `div` (1024 * 1024))


{- | 仕入を件数分記録する。進み具合を 1 万件ごとに、判断と記録の累計と一緒に示す。

会計日は 1 年に散らし、金額も変える。全部同じ日・同じ金額の帳簿は、実際の帳簿より偏る。
-}
generating :: Made -> Int -> IO (BookState, OpenLineage)
generating made count = do
    (state, held, _, _) <- foldM one (created made, held made, 0, 0) [2 .. fromIntegral count + 1]
    pure (state, held)
    where
        one (state, held, deciding, recording) seed = do
            (decided, committed) <-
                timed (expectCommitted (recordTransaction (envOn seed) state (varied seed)))
            (recorded, next) <- timed (recordEvents made held committed)
            let
                deciding' = deciding + decided
                recording' = recording + recorded
            when
                (seed `mod` 10000 == 0)
                ( printf
                    "generated %d purchases so far (deciding %.1f s, recording %.1f s)\n"
                    (seed - 1)
                    deciding'
                    recording'
                )
            pure (fst next, snd next, deciding', recording')
        varied seed =
            purchase {
                rtDate = addDays (fromIntegral (seed `mod` 365)) (fromGregorian 2027 1 1)
                , rtLines =
                    simpleLine Debit "1111" amount :| [simpleLine Credit "2012" amount]
                }
            where
                amount = 100000 + fromIntegral (seed `mod` 1000)


report :: Made -> (BookState, OpenLineage) -> (Integer, ReportKind) -> IO (BookState, OpenLineage)
report made (_, held) (seed, kind) = do
    -- 確定報告の基準には、保存前の仮の Tx ID ではなく、署名した記録の ID が要る。
    state <- chronicled <$> (readBook (desk made) held >>= either (fail . show) pure)
    committed <-
        expectCommitted
            ( finalizeReport
                (envOn (fromInteger seed))
                state
                ( FinalizeReportRequest
                    kind
                    ( case kind of
                        IncomeStatement ->
                            Between (fromGregorian 2027 1 1) (fromGregorian 2027 12 31)
                        _ -> AsOf (fromGregorian 2027 12 31)
                    )
                    PostedOnly
                    Nothing
                    []
                    Nothing
                )
            )
    recordEvents made held committed


appendOnce
    :: Made -> (BookState, OpenLineage) -> Int -> IO ((BookState, OpenLineage), (Double, T.Text))
appendOnce made (state, held) n = do
    let
        request =
            purchase {
                rtDate = addDays (toInteger n) (fromGregorian 2027 12 1)
                }
    committed <- expectCommitted (recordTransaction (envOn (900100 + fromIntegral n)) state request)
    (elapsed, next) <- timed (recordEvents made held committed)
    pure (next, (elapsed, responseEntry (committedResponse committed)))


recordEvents
    :: Made
    -> OpenLineage
    -> Committed r
    -> IO (BookState, OpenLineage)
recordEvents made held committed = do
    events <- maybe (fail "no events") pure (nonEmpty (toList (committedEvents committed)))
    after' <-
        recordIn (desk made) (localStore (folder made)) held (saying events)
            >>= either (fail . show) pure
    pure (committedState committed, after')


measureCommands :: Made -> T.Text -> IO ()
measureCommands made entry = do
    let
        root = takeDirectory (folder made)
        Desk book (Id peer) keys = desk made
        measure name args = do
            invocation <- either (fail . show) pure (parseInvocation (args <> ["--book", root]))
            let
                run = do
                    (elapsed, result) <- timed (runMaintenance mempty usualSubject keys peer invocation)
                    case result of
                        ExitSuccess -> pure elapsed
                        ExitFailure n -> fail (show n)
            first <- run
            second <- run
            third <- run
            printf
                "owl %s: median %.2f s (%.2f, %.2f, %.2f)\n"
                (name :: String)
                (median [first, second, third])
                first
                second
                third
    saveIdentityWithOrganization root book (Just (organization made))
    measure "status" ["status"]
    measure "trace" ["trace", T.unpack entry]


-- | 写しを作る初回の結果は捨て、2回目の帳簿を保持したまま、履歴を読む前に測る。
measureRetained :: Made -> IO ()
measureRetained made = do
    performMajorGC
    (first, _) <- timed (openMeasured made)
    printf "first open: %.3f s\n" first
    performMajorGC
    before <- getRTSStats
    (second, opened) <- timed (openMeasured made)
    -- 計測のために履歴の読込や生成に使った机まで生かさず、開いた帳簿だけを GC の根にする。
    stats <- bracket (newStablePtr opened) freeStablePtr \_ -> do
        performMajorGC
        getRTSStats
    printf
        "reopen: %.3f s, live after major GC: %d MiB\n"
        second
        (gcdetails_live_bytes (gc stats) `div` (1024 * 1024))
    printf "allocated during reopen: %d bytes\n" (allocated_bytes stats - allocated_bytes before)


openMeasured :: Made -> IO OpenLineage
openMeasured made =
    openLineage (organization made) (desk made) (localStore (folder made))
        >>= either (fail . show) pure


openOnce :: Made -> IO (Double, Double)
openOnce made = do
    (opening, opened) <- timed (openMeasured made)
    (readingTime, _) <-
        timed do
            reading <- readBook (desk made) opened >>= either (fail . show) pure
            evaluate (sum (map (length . snd) (transcript reading)))
    pure (opening, readingTime)


timed :: IO a -> IO (Double, a)
timed action = do
    start <- getMonotonicTime
    a <- action
    end <- getMonotonicTime
    pure (end - start, a)


median :: [Double] -> Double
median xs = case drop (length xs `div` 2) (sort xs) of
    m : _ -> m
    [] -> 0
