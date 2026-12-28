{- | 新しい保存（系譜型データベース）の規模の測定（設計書 12.4）。

合成した帳簿（仕入を件数分、確定した報告 3 件）を一時フォルダに作り、追記 1 件と、
開き直して状態を読む時間・メモリを測る。旧い保存は @owl-scale@ で同じ件数を測って比べる。

使い方：@cabal bench owl-lineage-scale --benchmark-options="100000"@。件数は第 1 引数（既定 10000）。
鍵はメモリ上の置き場に置くので、OS の資格情報ストアの時間は含まない。生成と測定は
同じプロセスの中で行う。
-}
module Main (main) where

import Control.Exception (evaluate)
import Control.Monad (foldM, when)
import Data.Foldable (toList)
import Data.List (sort)
import Data.List.NonEmpty (NonEmpty (..), nonEmpty)
import Data.Maybe (fromMaybe)
import Data.Time.Calendar (addDays, fromGregorian)
import Eyrie (localStore)
import GHC.Clock (getMonotonicTime)
import GHC.Stats (getRTSStats, getRTSStatsEnabled, max_mem_in_use_bytes)
import System.Environment (getArgs)
import System.IO (BufferMode (LineBuffering), hSetBuffering, stdout)
import System.Mem (performMajorGC)
import Text.Printf (printf)
import Text.Read (readMaybe)

import Application.Command.Env (Committed, committedEvents, committedState)
import Application.Command.Reporting.FinalizeReport (finalizeReport)
import Application.Command.Transaction.RecordTransaction (recordTransaction)
import Application.Port.Reporting.FinalizeReport
    ( FinalizeReportRequest (..)
    , ReportRangeRequest (..)
    )
import Application.Port.Transaction.RecordTransaction (RecordTransactionRequest (..))
import Domain.Book (BookState)
import Domain.Book.Account (Side (..))
import Domain.Reporting (ReportBasis (..), ReportKind (..))
import Infrastructure.Lineage.Chronicle (transcript)
import Infrastructure.Lineage.Recording (OpenLineage, openLineage, readBook, recordIn)
import Support.AppFixtures (envOn, expectCommitted, purchase)
import Support.AppFixtures.Transaction (simpleLine)
import Support.Lineage (Made (..), making, saying)


main :: IO ()
main = do
    hSetBuffering stdout LineBuffering
    args <- getArgs
    let
        count = fromMaybe 10000 (readMaybe =<< safeHead args)
    measureIn count
    where
        safeHead = \case
            x : _ -> Just x
            [] -> Nothing


measureIn :: Int -> IO ()
measureIn count = making \made -> do
    (generated, (state, held)) <- timed (generating made count)
    printf "generated %d purchases in %.1f s\n" count generated
    (reported, (state', held')) <- timed (foldM (report made) (state, held) (zip [900001 ..] kinds))
    printf "finalized 3 reports in %.1f s\n" reported
    (_, appends) <-
        foldM
            ( \(current, times) n -> do
                (next, elapsed) <- appendOnce made current n
                pure (next, elapsed : times)
            )
            ((state', held'), [])
            [1 .. 5 :: Int]
    printf "append one purchase: median %.3f s\n" (median appends)
    opens <- traverse (const (openOnce made)) [1 .. 5 :: Int]
    printf
        "open: median %.2f s, read: median %.2f s\n"
        (median (map fst opens))
        (median (map snd opens))
    performMajorGC
    enabled <- getRTSStatsEnabled
    when enabled do
        stats <- getRTSStats
        printf "max memory in use: %d MiB\n" (max_mem_in_use_bytes stats `div` (1024 * 1024))
    where
        kinds = [TrialBalance, BalanceSheet, IncomeStatement]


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
report made (state, held) (seed, kind) = do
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


appendOnce :: Made -> (BookState, OpenLineage) -> Int -> IO ((BookState, OpenLineage), Double)
appendOnce made (state, held) n = do
    let
        request =
            purchase {
                rtDate = addDays (toInteger n) (fromGregorian 2027 12 1)
                }
    committed <- expectCommitted (recordTransaction (envOn (900100 + fromIntegral n)) state request)
    (elapsed, next) <- timed (recordEvents made held committed)
    pure (next, elapsed)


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


openOnce :: Made -> IO (Double, Double)
openOnce made = do
    (opening, opened) <-
        timed
            ( openLineage (organization made) (desk made) (localStore (folder made))
                >>= either (fail . show) pure
            )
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
