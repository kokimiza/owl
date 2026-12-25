-- | 再現できる乱数（SplitMix64）。時計・実行環境に依存しない（設計書 6.24.7.7）
module Query.Forecast.Random
    ( splitMixNext
    , uniform01
    , normal01
    )
where

import Data.Bits (shiftR, xor)
import Data.Word (Word64)


-- 乱数（SplitMix64） --------------------------------------------------------

splitMixNext :: Word64 -> (Word64, Word64)
splitMixNext seed =
    let
        seed' = seed + 0x9E3779B97F4A7C15
        z1 = (seed' `xor` (seed' `shiftR` 30)) * 0xBF58476D1CE4E5B9
        z2 = (z1 `xor` (z1 `shiftR` 27)) * 0x94D049BB133111EB
        z3 = z2 `xor` (z2 `shiftR` 31)
    in
        (z3, seed')


-- | [0,1) の一様乱数と次のシード。
uniform01 :: Word64 -> (Double, Word64)
uniform01 seed =
    let
        (word, seed') = splitMixNext seed
    in
        (fromIntegral (word `shiftR` 11) / 9007199254740992, seed')


-- | Box–Muller 法による標準正規乱数。
normal01 :: Word64 -> (Double, Word64)
normal01 seed =
    let
        (u1, seed1) = uniform01 seed
        (u2, seed2) = uniform01 seed1
        radius = sqrt (-2 * log (max 1e-12 u1))
    in
        (radius * cos (2 * pi * u2), seed2)
