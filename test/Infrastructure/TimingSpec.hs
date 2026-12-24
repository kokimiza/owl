-- | 処理時間の計測（設計書 11.7.3、UX-020）。
module Infrastructure.TimingSpec (spec) where

import Control.Concurrent (threadDelay)
import Control.Exception (ArithException (..), evaluate)
import Test.Hspec

import Infrastructure.Timing (Elapsed (..), Stage (..), drainTimings, measure, newTimingSink, timed)


spec :: Spec
spec = describe "UX-020 11.7.3 処理時間の計測" do
    it "evaluates the result to the end before it stops the clock" $
        -- 'Just' の中身は弱頭部正規形では評価されない。最後まで評価すれば 0 の除算がここで起きる
        timed (pure (Just (1 `div` (0 :: Int)))) `shouldThrow` (== DivideByZero)
    it "covers the time the action takes" $ do
        (_, Elapsed nanoseconds) <- timed (threadDelay 20_000)
        nanoseconds `shouldSatisfy` (>= 20_000_000)
    it "returns the result unchanged" $ do
        (result, _) <- timed (evaluate (sum [1 .. 100 :: Integer]))
        result `shouldBe` 5050
    describe "11.7.3 内訳の受け皿" do
        it "adds up the time of each stage, lists them in stage order and empties the sink" $ do
            sink <- newTimingSink
            measure sink Saving (threadDelay 10_000)
            measure sink Reading (threadDelay 10_000)
            measure sink Saving (threadDelay 10_000)
            drained <- drainTimings sink
            map fst drained `shouldBe` [Reading, Saving]
            [n | (Saving, Elapsed n) <- drained] `shouldSatisfy` all (>= 20_000_000)
            drainTimings sink `shouldReturn` []
        it "returns what the measured action returns" $ do
            sink <- newTimingSink
            measure sink Querying (pure (42 :: Int)) `shouldReturn` 42
