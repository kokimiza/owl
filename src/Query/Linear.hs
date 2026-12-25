{- | 予測のモデル（'Query.Forecast'・'Query.AdvancedForecast'）が使う小さな連立一次方程式と逆行列。

部分ピボット付きのガウス・ジョルダン法。行列は行のリストで持ち、添字で取り出さない（全域）。
ピボットの絶対値が 1e-12 未満なら特異として 'Nothing' を返す。
-}
module Query.Linear
    ( solveLinear
    , invertMatrix
    , multiplyMatrix
    )
where

import Control.Monad (guard)
import Data.Foldable (maximumBy)
import Data.List (transpose)
import Data.List.NonEmpty (nonEmpty)
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Ord (comparing)


-- | @A x = b@ を解く。正方でない・大きさが合わない・特異なら 'Nothing'。
solveLinear :: [[Double]] -> [Double] -> Maybe [Double]
solveLinear matrix vector = do
    guard (length matrix == n && all ((== n) . length) matrix)
    concat <$> gaussJordan n (zipWith (\row v -> row <> [v]) matrix vector)
    where
        n = length vector


-- | 逆行列。正方でない・特異なら 'Nothing'。
invertMatrix :: [[Double]] -> Maybe [[Double]]
invertMatrix matrix = do
    guard (all ((== n) . length) matrix)
    gaussJordan
        n
        [row <> [if j == i then 1 else 0 | j <- [0 .. n - 1]] | (i, row) <- zip [0 :: Int ..] matrix]
    where
        n = length matrix


-- | 拡大行列 @[A | B]@（A は n 列）を @[I | X]@ にし、X の行を返す。
gaussJordan :: Int -> [[Double]] -> Maybe [[Double]]
gaussJordan n = go 0
    where
        go col rows
            | col >= n = Just (map (drop n) rows)
            | otherwise = do
                let
                    (settled, rest) = splitAt col rows
                (pivotRow, others) <- choosePivot col rest
                pivot <- at col pivotRow
                guard (abs pivot >= 1e-12)
                let
                    normalized = map (/ pivot) pivotRow
                    reduce row = zipWith (\x y -> x - factor row * y) row normalized
                    factor row = fromMaybe 0 (at col row)
                go (col + 1) (map reduce settled <> [normalized] <> map reduce others)
        -- 列 col の絶対値が最大の行（同じなら先の行）と、残りの行（順序を保つ）
        choosePivot col rows = do
            candidates <- nonEmpty (zip [0 :: Int ..] rows)
            let
                (index, row) = maximumBy (comparing (\(i, r) -> (abs (fromMaybe 0 (at col r)), negate i))) candidates
            pure (row, [r | (i, r) <- zip [0 ..] rows, i /= index])
        at i row = listToMaybe (drop i row)


-- | 行列の積。
multiplyMatrix :: [[Double]] -> [[Double]] -> [[Double]]
multiplyMatrix a b = [[sum (zipWith (*) row column) | column <- transpose b] | row <- a]
