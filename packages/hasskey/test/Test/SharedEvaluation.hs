-- | Make several cores evaluate one unevaluated value at the same time.
module Test.SharedEvaluation (wrongAnswers) where

import Control.Concurrent
import Control.Exception (bracket, evaluate)
import Control.Monad (replicateM_, void, when)
import Data.Traversable (for)
import GHC.Conc (par)


{- | How often a value differed from the expected one. Four threads each build
@rounds@ unevaluated values and ask for every one from six computations at
once; every other value is also started by a thread that is killed part-way.

The computations are sparks: threads woken through an 'MVar' start too late to
overlap, and the test would then pass without checking anything.
-}
wrongAnswers :: Eq a => Int -> a -> (Int -> a) -> IO Int
wrongAnswers rounds expected compute =
    bracket (getNumCapabilities <* setNumCapabilities 4) setNumCapabilities $ \_ -> do
        counts <- for [1 .. 4 :: Int] $ \_ -> do
            done <- newEmptyMVar
            _ <- forkIO (counting 0 1 >>= putMVar done)
            pure done
        sum <$> traverse takeMVar counts
    where
        counting :: Int -> Int -> IO Int
        counting !wrong n
            | n > rounds = pure wrong
            | otherwise = do
                let
                    value = compute n
                    verdict = if value == expected then 0 else 1 :: Int
                    readers = [verdict + 0 * reader | reader <- [1 .. 6]]
                when (even n) $ do
                    started <- newEmptyMVar
                    first <- forkIO (putMVar started () >> void (evaluate (value == expected)))
                    takeMVar started
                    replicateM_ (n `mod` 7) yield
                    killThread first
                found <- evaluate (foldr par (sum readers) readers)
                counting (if found == 0 then wrong else wrong + 1) (n + 1)
