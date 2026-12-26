-- | ヒープをたどって、計算を先送りにした値（サンク）が残っていないかを調べる。
module Support.Heap
    ( deferredWithin
    , closuresWithin
    )
where

import Control.Exception (evaluate)
import Data.List (intercalate)
import GHC.Exts.Heap
import System.Mem (performMajorGC)


{- | @value@ からたどれる、計算し終えていない値の場所（外側からの構成子の名前。リストの @:@ は一度だけ書く。多くても @limit@ 個）。

サンクの中身はたどらない。値の共有は区別しないので、共有の多い大きな値には使わない。
-}
deferredWithin :: Int -> a -> IO [String]
deferredWithin limit value = do
    -- 計算し終えた値への間接参照を、値そのものに置き換えさせる
    performMajorGC
    whole <- evaluate value
    go [] [([], asBox whole)]
    where
        go found = \case
            [] -> pure (reverse found)
            _ | length found >= limit -> pure (reverse found)
            (path, Box inner) : rest ->
                getClosureData inner >>= \case
                    ThunkClosure {} -> go (place path : found) rest
                    SelectorClosure {} -> go (place path : found) rest
                    APClosure {} -> go (place path : found) rest
                    IndClosure {indirectee = next} -> go found ((path, next) : rest)
                    BlackholeClosure {indirectee = next} -> go found ((path, next) : rest)
                    ConstrClosure {ptrArgs = parts, name = constructor} ->
                        go found (map (within constructor path,) parts <> rest)
                    _ -> go found rest
        within constructor = \case
            path@(outer : _) | outer == constructor, constructor == ":" -> path
            path -> constructor : path
        place = intercalate " > " . reverse


-- | @value@ からたどれるヒープの値の数（共有は区別しない。多くても @limit@ まで数える）。
closuresWithin :: Int -> a -> IO Int
closuresWithin limit value = do
    performMajorGC
    whole <- evaluate value
    go 0 [asBox whole]
    where
        go n = \case
            [] -> pure n
            _ | n >= limit -> pure n
            Box inner : rest -> do
                closure <- getClosureData inner
                go (n + 1) (allClosures closure <> rest)
