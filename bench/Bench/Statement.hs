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
        imports size state n = decided judged {judgedBook = state} [importingAs "bank" n created (n * 20) (rowsUpTo size)]
        imported size = foldl' applyEvent empty' (imports size empty' 1)
        books = [(size, imported size) | size <- [1000, 4000, 16000]]
    _ <- pure $! deepForce empty'
    _ <- pure $! deepForce (map snd books)
    pure
        [ bgroup
            "statement"
            ( [ bench "import 1000 rows" (whnf (deepForce . imports 1000 empty') 1)
              , bench
                    "import 1000 rows that were imported before"
                    (whnf (deepForce . imports 1000 (imported 1000)) 2)
              ]
                <> [bench ("check a book of " <> show size <> " rows") (whnf findings book) | (size, book) <- books]
            )
        ]


findings :: BookState -> Int
findings = sum . map (length . checkFindings) . checkBook emptyCheckInputs


rowsUpTo :: Int -> [RawRow]
rowsUpTo size =
    [rowOf ("支払 " <> T.show i) (T.show (1_000_000 - i)) (T.show (negate i)) | i <- [1 .. size]]
