{- | 統合が交差して積み重なった履歴。

統合には署名が要らないので、鍵を一度でも持った者なら、いくらでも作れる。計算の手間が段数に応じて倍々に増えれば、少ない
コミットで、ほかの端末を止められる。
-}
module LadderSpec (spec) where

import System.Timeout (timeout)
import Test.Hspec

import Data.Map.Strict qualified as Map

import Eyrie
import Eyrie.Testing.Bank
import Eyrie.Testing.Scenario
import Support


spec :: Spec
spec = describe "統合の積み重ね" do
    it "NFR-EYR-004 交差した統合の古い所に続けて書かれても、手間が段数に対して倍々に増えない" do
        let
            late = entry 9_001 (sampleId (tip 40 0)) (founder origin) [Deposit 0 0 7]
            whole = ladder <> [late]
            fetch = reads' (bodiesOf (founding origin : whole))
            settledIn ws from = advance bank fetch (map footprint ws) from
        done <- timeout 10_000_000 do
            start' <- evaluate bank fetch (footprint (founding origin)) >>= either (fail . show) pure
            one <- settledIn ladder start' >>= (settledIn [late] . evaluation)
            other <- settledIn whole start'
            let
                answer p = (Map.size (judgements (evaluation p)), adoptedHeads (evaluation p), reading (evaluation p))
            answer one `shouldBe` answer other
        done `shouldBe` Just ()


-- | 三つの分岐を二つずつ合わせる段を、120 段重ねる。
ladder :: [Recorded]
ladder =
    [entry (tip 0 k) origin (founder origin) [Deposit 0 0 (k + 1)] | k <- [0 .. 2]]
        <> [ mergeOf (tip level k) [tip (level - 1) j | j <- [0 .. 2], j /= k]
           | level <- [1 .. 120]
           , k <- [0 .. 2]
           ]


tip :: Int -> Int -> Int
tip level k = 10 + 3 * level + k
