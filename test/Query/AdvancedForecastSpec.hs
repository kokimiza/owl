-- | 多状態モデル・BSTS・階層ベイズ（設計書 6.24.7.3・6.24.7.5）のテスト。
module Query.AdvancedForecastSpec (spec) where

import Data.Foldable
    ( for_
    , traverse_
    )
import Test.Hspec

import Data.Text qualified as T

import Query.AdvancedForecast
import Query.Forecast (adoptIfImproves)
import Support.Fixtures (expectJust)


approx :: Double -> Double -> Expectation
approx actual expected = actual `shouldSatisfy` (\x -> abs (x - expected) < 1e-6)


spec :: Spec
spec = do
    describe "競合リスクの累積発生（Aalen–Johansen）" $ do
        it "決済と貸倒れと生存の合計は1" $ do
            let
                hazards = [(0.2, 0.05), (0.3, 0.1), (0.5, 0.1)]
                rows = competingRisksCif hazards
            length rows `shouldBe` 3
            traverse_
                ( \(_, settled, writtenOff, survival) ->
                    approx (settled + writtenOff + survival) 1
                )
                rows
            -- 1期目: 決済0.2、貸倒0.05、生存0.75
            case rows of
                (_, s1, w1, v1) : _ -> do
                    approx s1 0.2
                    approx w1 0.05
                    approx v1 0.75
                [] -> expectationFailure "rows empty"
        it "ハザードの合計が1を超える入力は切り詰めず拒否相当に正規化しない" $
            competingRisksCif [(0.8, 0.5)] `shouldBe` []
        it "空入力は空" $
            competingRisksCif [] `shouldBe` []

    describe "吸収マルコフ連鎖（Cyertほか1962）" $ do
        it "基本行列と吸収確率を求める" $ do
            -- 帯0: 滞在0.5、帯1へ0.3、決済0.15、貸倒0.05
            -- 帯1: 滞在0.4、決済0.4、貸倒0.2
            let
                q = [[0.5, 0.3], [0, 0.4]]
                r = [[0.15, 0.05], [0.4, 0.2]]
            analysis <- expectJust "absorbing analysis" (absorbingAnalysis q r)
            -- 帯1から: 決済 0.4/0.6=2/3、貸倒1/3、滞在 1/0.6
            case (aaAbsorption analysis, aaExpectedSojourn analysis) of
                ([_, [settled, writtenOff]], [_, sojourn]) -> do
                    approx settled (2 / 3)
                    approx writtenOff (1 / 3)
                    approx sojourn (1 / 0.6)
                other -> expectationFailure ("unexpected shape: " <> show other)
            traverse_ (\row -> approx (sum row) 1) (aaAbsorption analysis)
        it "吸収しない行列はNothing" $
            absorbingAnalysis [[1]] [[0]] `shouldBe` Nothing
        it "遷移の数え上げから行列を作る" $ do
            let
                counts =
                    [ TransitionCount (OpenBand 0) (OpenBand 0) 50
                    , TransitionCount (OpenBand 0) SettledState 40
                    , TransitionCount (OpenBand 0) WrittenOffState 10
                    , TransitionCount (OpenBand 1) SettledState 10
                    ]
                matrix = transitionMatrix 2 counts
            matrix `shouldBe` [[0.5, 0, 0.4, 0.1], [0, 0, 1, 0]]

    describe "部分決済の比率" $ do
        it "平均と分位点" $ do
            summary <- expectJust "partial payment summary" (partialPaymentSummary [0.25, 0.5, 0.5, 1])
            approx (ppsMean summary) 0.5625
            approx (ppsMedian summary) 0.5
            ppsCount summary `shouldBe` 4
        it "範囲外は除き、空ならNothing" $ do
            partialPaymentSummary [] `shouldBe` Nothing
            partialPaymentSummary [2, -1] `shouldBe` Nothing

    describe "階層ベイズ（取引先の変量効果、部分プーリング）" $ do
        it "件数の多い群の効果はデータに寄り、少ない群は縮む" $ do
            let
                obs groupName n events =
                    [ GroupObservation
                        (T.pack groupName)
                        1
                        (i <= events)
                        []
                    | i <- [1 .. n :: Int]
                    ]
                observations =
                    obs "fast" 200 160 <> obs "slow" 200 20 <> obs "tiny" 2 2
            hazard <- expectJust "hierarchical hazard" (fitHierarchicalHazard 42 4000 observations)
            let
                effectOf name =
                    lookup (T.pack name) (hhGroupEffects hazard)
            hhSigma hazard `shouldSatisfy` (> 0)
            case (effectOf "fast", effectOf "slow", effectOf "tiny") of
                (Just fast, Just slow, Just tiny) -> do
                    fast `shouldSatisfy` (> slow)
                    -- 2件全て決済でも、200件のfastより極端にはならない
                    tiny `shouldSatisfy` (< fast + 1)
                _ -> expectationFailure "group effects missing"
        it "FR-MGT-009 慣らしで近づいた値から標本を集め、初期値からやり直さない" $ do
            -- 1% だけ決済する群：切片と効果の和の真の値は log (-log 0.99) ≒ -4.6 で、初期値 0 から遠い
            let
                observations = [GroupObservation (T.pack "a") 1 (i <= 4) [] | i <- [1 .. 400 :: Int]]
                totalOf estimate = hhIntercept estimate + sum (map snd (hhGroupEffects estimate))
            for_ [1, 7, 42] \seed -> do
                estimate <- expectJust "hierarchical hazard" (fitHierarchicalHazard seed 100 observations)
                totalOf estimate `shouldSatisfy` (< -3.6)
        it "同じシードでは再現する" $ do
            let
                observations =
                    [GroupObservation (T.pack "a") 1 (i <= 30) [] | i <- [1 .. 50 :: Int]]
            fitHierarchicalHazard 7 500 observations
                `shouldBe` fitHierarchicalHazard 7 500 observations
        it "観測がなければNothing" $
            fitHierarchicalHazard 1 100 ([] :: [GroupObservation T.Text]) `shouldBe` Nothing

    describe "BSTS（Scott & Varian 2014）" $ do
        it "トレンドと季節のある系列を予測し、区間が広がる" $ do
            let
                series =
                    [ 100 + 2 * fromIntegral t + (if even t then 10 else -10)
                    | t <- [0 .. 47 :: Int]
                    ]
            forecast <- expectJust "BSTS forecast" (fitBsts (BstsSpec 2 6 1234 2000) series)
            case bfQuantiles forecast of
                quantiles@[(lo1, med1, hi1), _, _, _, _, (lo6, _, hi6)] -> do
                    length quantiles `shouldBe` 6
                    med1 `shouldSatisfy` (> 180)
                    lo1 `shouldSatisfy` (< med1)
                    hi1 `shouldSatisfy` (> med1)
                    (hi6 - lo6) `shouldSatisfy` (>= (hi1 - lo1) * 0.8)
                other -> expectationFailure ("expected 6 quantiles: " <> show other)
        it "短すぎる系列はNothing" $
            fitBsts (BstsSpec 12 3 1 100) [1, 2, 3] `shouldBe` Nothing
        it "同じシードでは再現する" $ do
            let
                series = [50 + fromIntegral (t `mod` 4) | t <- [0 .. 23 :: Int]]
            fitBsts (BstsSpec 4 3 9 500) series
                `shouldBe` fitBsts (BstsSpec 4 3 9 500) series

    describe "複合ポアソン（不定期の入出金）" $ do
        it "頻度と金額の平均・分散を推定する" $ do
            estimate <-
                expectJust "compound Poisson" (estimateCompoundPoisson [0, 1, 2, 1, 0, 2] [100, 200, 300])
            approx (cpRate estimate) 1
            approx (cpAmountMean estimate) 200
            cpAmountVariance estimate `shouldSatisfy` (> 0)
        it "空ならNothing" $
            estimateCompoundPoisson [] [] `shouldBe` Nothing

    describe "採用ゲート（DEC-035）" $ do
        it "基準より改善した場合だけ採用する" $ do
            adoptIfImproves 10 9 `shouldBe` True
            adoptIfImproves 10 10 `shouldBe` False
            adoptIfImproves 10 11 `shouldBe` False

    describe "行列の逆行列" $ do
        it "既知の逆行列" $ do
            inverse <- expectJust "inverse" (invertMatrix [[2, 0], [0, 4]])
            case inverse of
                [[a, b], [c, d]] -> traverse_ (uncurry approx) [(a, 0.5), (b, 0), (c, 0), (d, 0.25)]
                other -> expectationFailure ("expected a 2x2 matrix: " <> show other)
        it "特異行列はNothing" $
            invertMatrix [[1, 2], [2, 4]] `shouldBe` Nothing
