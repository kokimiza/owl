-- | 一つの未計算の値を、複数のコアが同時に求める状況を作る。
module Sharing (Interruption (..), wrongAnswers) where

import Control.Concurrent
import Control.Exception (SomeException, evaluate, throwIO, try)
import Control.Monad (replicateM_, void, when)
import Data.Traversable (for)
import GHC.Conc (par)


-- | 最初に求め始めたスレッドを、途中で止めるか。
data Interruption = Uninterrupted | Interrupted
    deriving stock (Eq, Show)


{- | 正しい値と違った回数。未計算の値を @rounds@ 個ずつ、4 つのスレッドが作り、どれも 6 つの計算から同時に求める。

スレッドを起こして求めさせる形では、起きるまでに計算が終わるので重ならない。'par' で空いているコアに拾わせる。
-}
wrongAnswers :: Eq a => Interruption -> Int -> a -> (Int -> a) -> IO Int
wrongAnswers interruption rounds expected compute = do
    counts <- for [1 .. 4 :: Int] \_ -> do
        done <- newEmptyMVar
        _ <- forkIO (try (counting 0 1) >>= putMVar done)
        pure done
    sum <$> traverse (\done -> takeMVar done >>= either (throwIO @SomeException) pure) counts
    where
        counting :: Int -> Int -> IO Int
        counting !wrong n
            | n > rounds = pure wrong
            | otherwise = do
                let
                    value = compute n
                    verdict = if value == expected then 0 else 1 :: Int
                    readers = [verdict + 0 * reader | reader <- [1 .. 6]]
                when (interruption == Interrupted) do
                    started <- newEmptyMVar
                    first <- forkIO (putMVar started () >> void (evaluate value))
                    takeMVar started
                    replicateM_ (n `mod` 7) yield
                    killThread first
                found <- evaluate (foldr par (sum readers) readers)
                counting (if found == 0 then wrong else wrong + 1) (n + 1)
