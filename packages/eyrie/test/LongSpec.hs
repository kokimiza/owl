{- | 履歴が長くなっても、一つ加える手間が増えないこと（NFR-EYR-002）。

時間は機械の混み具合で変わるので、割り当てたメモリの量で比べる。
-}
module LongSpec (spec) where

import Control.Monad (foldM)
import Data.Foldable (for_)
import Data.IORef (mkWeakIORef, newIORef, readIORef)
import Data.Maybe (isJust)
import System.Mem (getAllocationCounter, performMajorGC)
import System.Mem.Weak (deRefWeak)
import Test.Hspec

import Control.Exception qualified as Strictly
import Data.Set qualified as Set

import Eyrie
import Eyrie.Testing.Bank
import Eyrie.Testing.Scenario
import Support


spec :: Spec
spec = describe "長い履歴" do
    for_ [("何も起きていない", []), ("失効があり、除外されたコミットがある", troubled)] \(name, before') ->
        it ("NFR-EYR-002 " <> name <> "履歴で、加える手間が長さによらない") do
            short <- costAfter bank before' 500
            long <- costAfter bank before' 8_000
            long `shouldSatisfy` (< 2 * short)

    it "NFR-EYR-002 規則が初めの頃の記録を知っていたかを尋ねても、加える手間が長さによらない" do
        let
            asking =
                bank {
                    rule = Rule (start (rule bank)) \at said s -> if self at == origin || knows at origin then step (rule bank) at said s else Left NotPositive
                    }
        short <- costAfter asking [] 500
        long <- costAfter asking [] 8_000
        long `shouldSatisfy` (< 2 * short)

    -- 残すと、加えるたびに、それまでの記録の全体がメモリに積み上がる
    it "NFR-EYR-001 利用側の状態が、書いた時点の様子を計算せずに抱えても、本文の読み手は残らない" do
        first <-
            evaluate hoarding (reads' bodies) (footprint (founding origin)) >>= either (fail . show) pure
        (end, readers) <- foldM reading' (first, []) (take 3 chain)
        performMajorGC
        left <- traverse (fmap isJust . deRefWeak) readers
        judgementOf end (sampleId 1_003) `shouldBe` Just Adopted
        left `shouldBe` [False, False, False]
        case reading end of
            Agreed _ seen -> [knows at origin | at <- seen] `shouldBe` [True, True, True, False]
            Conflicted _ -> expectationFailure "合わない"
    where
        chain =
            [ entry (1_000 + k) (if k == 1 then origin else sampleId (999 + k)) (founder origin) [] | k <- [1 ..]
            ]
        bodies = bodiesOf [founding origin]
        hoarding :: Rules Permission [Event] [Standpoint Permission] Problem
        hoarding = Rules (powers bank) (chosen bank) (Rule [] (\at _ seen -> Right (at : seen)))
        reading' (e, readers) w = do
            cell <- newIORef bodies
            watched <- mkWeakIORef cell (pure ())
            progress <-
                advance hoarding (\i -> readIORef cell >>= \known -> reads' known i) [footprint w] e
            next <- Strictly.evaluate (evaluation progress)
            pure (next, watched : readers)


-- | 一直線の履歴に、さらに 20 件を一つずつ加えるときの、一件あたりの割り当て。
costAfter :: Rules Permission [Event] Balances Problem -> [Recorded] -> Int -> IO Double
costAfter rules before' n = do
    first <- evaluate rules fetch (footprint (founding origin)) >>= either (fail . show) pure
    grown <- evaluation <$> advance rules fetch (map footprint (before' <> line)) first
    _ <- Strictly.evaluate (looked grown)
    from <- getAllocationCounter
    end <-
        foldM
            ( \e w ->
                evaluation <$> advance rules fetch [footprint w] e >>= \e' -> e' <$ Strictly.evaluate (looked e')
            )
            grown
            more
    to <- getAllocationCounter
    adoptedHeads end `shouldBe` Set.singleton (sampleId (first' + n + 20))
    pure (fromIntegral (from - to) / 20)
    where
        first' = 1_000
        fetch = reads' (bodiesOf (founding origin : before' <> line <> more))
        (line, more) = splitAt n [link k | k <- [1 .. n + 20]]
        link k =
            entry
                (first' + k)
                (if k == 1 then start' else sampleId (first' + k - 1))
                (founder origin)
                [Deposit 0 0 1]
        start' = if null before' then origin else sampleId 10
        looked e = case reading e of
            Agreed heads' _ -> length [() | i <- Set.toList heads', Just Adopted <- [judgementOf e i]]
            Conflicted _ -> 0


-- | 失効（10）と、それを知らずに書かれて除外されるコミット（11〜30）。
troubled :: [Recorded]
troubled =
    control 10 origin (founder origin) (Revoke (deputy origin))
        : [ entry k (if k == 11 then origin else sampleId (k - 1)) (deputy origin) [Deposit 0 0 1]
          | k <- [11 .. 30]
          ]
