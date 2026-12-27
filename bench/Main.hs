{- | 実行時間とメモリの計測（tasty-bench。CLAUDE.md 8 の REFACTOR）。

テストで使う履歴（全種類のイベントを生む 'richHistory'、12 か月の締め）と、件数を増やした入力で、
ユースケース・再生・符号化・読み取りモデル・規則の選択・IPC の符号化を測る。
件数を増やす計測は、計算量の悪化（二乗になるなど）を見つけるためのもの。

使い方は justfile（@just bench@・@just bench-save@・@just bench-compare@）。
-}
module Main (main) where

import Test.Tasty.Bench (defaultMain)

import Bench.Core (coreBenchmarks)
import Bench.Evidence (evidenceBenchmarks)
import Bench.Export (exportBenchmarks)
import Bench.Management (managementBenchmarks)
import Bench.Master (masterBenchmarks)
import Bench.Material (prepareMaterial)
import Bench.Member (memberBenchmarks)
import Bench.Query (queryBenchmarks)
import Bench.Screen (screenBenchmarks)
import Bench.Statement (statementBenchmarks)


main :: IO ()
main = do
    material <- prepareMaterial
    statement <- statementBenchmarks
    defaultMain
        ( concat
            [ coreBenchmarks material
            , queryBenchmarks material
            , exportBenchmarks material
            , masterBenchmarks material
            , evidenceBenchmarks material
            , memberBenchmarks
            , managementBenchmarks material
            , screenBenchmarks material
            , statement
            ]
        )
