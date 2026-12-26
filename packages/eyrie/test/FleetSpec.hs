{- | 10 台の模擬（設計書 9.5、FR-EYR-056、FR-EYR-120）。

遅延・切断・並行する記録・失効・復旧を混ぜる。時計は仮想なので、待つ試験でも、実際には待たない。
-}
module FleetSpec (spec) where

import Test.Hspec
import Test.QuickCheck

import Eyrie.Testing.Fleet


spec :: Spec
spec = describe "10 台の模擬" do
    it "FR-EYR-056 FR-EYR-120 遅延・切断・失効・復旧を混ぜても、同じ答えに落ち着き、統合は記録の数を超えない" $
        withNumTests 8 $
            forAll (chooseInt (1, 1_000_000)) \seed ->
                ioProperty do
                    o <- sail rough seed
                    pure . counterexample (show o) $
                        conjoin
                            [ property (agreed o)
                            , problems o === []
                            , tipsLeft o === 1
                            , property (written o >= 25)
                            , property (merges o <= written o)
                            ]

    it "FR-EYR-120 30 件を一斉に記録しても、統合は記録の数を超えない" $
        withNumTests 4 $
            forAll (chooseInt (1, 1_000_000)) \seed ->
                ioProperty do
                    o <- sail calm {within = 1_000} seed
                    pure (counterexample (show o) (agreed o && merges o <= written o && written o == 30))

    it "FR-EYR-120 待つ規定を外すと、統合が増え続ける" do
        stormy <- traverse (sail calm {within = 1_000, policy = Promptly}) [1, 2]
        [merges o > 5 * written o | o <- stormy] `shouldBe` [True, True]

    it "FR-EYR-056 FR-EYR-119 統合を後回しにして先端が分かれていても、答えは同じ" do
        lazy <- traverse (sail rough {policy = WhenWriting}) [1 .. 6]
        map agreed lazy `shouldBe` map (const True) lazy
        any ((> 1) . tipsLeft) lazy `shouldBe` True

    it "FR-EYR-102 失効した端末の記録も履歴に入り、除外されている" do
        some <- traverse (sail rough) [1 .. 6]
        sum (map excluded some) `shouldSatisfy` (> 0)
        map problems some `shouldBe` map (const []) some
    where
        rough =
            calm {
                within = 60_000
                , latency = (20, 800)
                , slowly = 20
                , outages = 15
                , outageLasts = (2_000, 30_000)
                , dismissal = True
                , recovery = True
                }
