-- | 明細の取込と、取り込んだ明細がある帳簿の点検のベンチ。
module Bench.Statement (statementBenchmarks) where

import Test.Tasty.Bench

import Data.Text qualified as T

import Bench.Material (deepForce)
import Domain.Book (BookState, applyEvent, checkBook, emptyCheckInputs)
import Domain.Book.Step (Judged (..))
import Domain.Ingestion (RawRow)
import Domain.Shared.Check (checkFindings)
import Support.AppFixtures (bookCreated)
import Support.StatementSteps
import Support.Stepping (decided)


statementBenchmarks :: IO [Benchmark]
statementBenchmarks = do
    created <- bookCreated
    judged <- either (fail . show) pure (statementBase created)
    let
        empty' = judgedBook judged
        -- 番号は、行の識別子が重ならないだけ離す
        imports state n = decided judged {judgedBook = state} [importingAs "bank" n created (n * 20) rows]
        imported = foldl' applyEvent empty' (imports empty' 1)
    _ <- pure $! deepForce empty'
    _ <- pure $! deepForce imported
    pure
        [ bgroup
            "statement"
            [ bench "import 1000 rows" (whnf (deepForce . imports empty') 1)
            , bench "import 1000 rows that were imported before" (whnf (deepForce . imports imported) 2)
            , bench "check a book of 1000 rows" (whnf findings imported)
            ]
        ]


findings :: BookState -> Int
findings = sum . map (length . checkFindings) . checkBook emptyCheckInputs


rows :: [RawRow]
rows =
    [rowOf ("支払 " <> T.show i) (T.show (1_000_000 - i)) (T.show (negate i)) | i <- [1 .. 1000 :: Int]]
