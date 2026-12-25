-- | 過去の時点からの予測を実績と比べる検証
module Query.Forecast.Validation
    ( BacktestCase (..)
    , BacktestCaseResult (..)
    , ForecastValidationView (..)
    , forecastValidation
    )
where

import Data.List (unsnoc)
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Time.Calendar (Day)

import Domain.Shared.Money (Money (..), minor)
import Query.Forecast.CashFlow
import Query.Forecast.Input
import Query.Forecast.Liquidity
import Query.Forecast.Metric
import Query.Forecast.Survival


-- バックテスト --------------------------------------------------------------

data BacktestCase = BacktestCase {
    bcOrigin :: Day
    , bcSpec :: ForecastSpec
    , bcOpening :: Money
    , bcTraining :: [SettlementObservation]
    -- ^ 起点の時点で記録済みだった情報だけ（記録軸で切るのは呼び出し側の責務）
    , bcItems :: [ForecastItem]
    , bcScheduled :: [ScheduledFlow]
    , bcActual :: [Integer]
    -- ^ ステップごとの実績残高
    }
    deriving stock (Eq, Show)


data BacktestCaseResult = BacktestCaseResult {
    bcrOrigin :: Day
    , bcrMae :: Double
    , bcrBaselineMae :: Double
    , bcrCrps :: Double
    , bcrCoverage :: Double
    , bcrProbabilistic :: Bool
    }
    deriving stock (Eq, Show)


data ForecastValidationView = ForecastValidationView {
    fvvCases :: [BacktestCaseResult]
    , fvvMae :: Double
    , fvvBaselineMae :: Double
    , fvvRmse :: Double
    , fvvMase :: Double
    , fvvBrier :: Double
    , fvvCrps :: Double
    , fvvPinball :: Double
    , fvvCoverage :: Double
    , fvvImprovesOnBaseline :: Bool
    , fvvAdoptable :: Bool
    -- ^ 基準より改善した場合にだけ採用可能（改善しなければ既定にしない）
    }
    deriving stock (Eq, Show)


{- | ローリングオリジンのバックテスト。

各起点の予測は、その起点の時点で記録済みだった情報（'bcTraining'・
'bcItems'）だけから作る。モデルの採用可否は、同じ起点の集合で
期日ベースの基準より MAE が改善した場合にだけ真になる。
-}
forecastValidation :: [BacktestCase] -> ForecastValidationView
forecastValidation cases =
    ForecastValidationView {
        fvvCases = results
        , fvvMae = meanOf bcrMae
        , fvvBaselineMae = meanOf bcrBaselineMae
        , fvvRmse = rmseAll
        , fvvMase = maseAll
        , fvvBrier = brierAll
        , fvvCrps = meanOf bcrCrps
        , fvvPinball = pinballAll
        , fvvCoverage = meanOf bcrCoverage
        , fvvImprovesOnBaseline = improves
        , fvvAdoptable = improves
        }
    where
        evaluated = map evaluate cases
        results = [r | (r, _, _, _) <- evaluated]
        meanOf f
            | null results = 0
            | otherwise = sum (map f results) / fromIntegral (length results)
        improves =
            not (null results)
                && all bcrProbabilistic results
                && adoptIfImproves (meanOf bcrBaselineMae) (meanOf bcrMae)
        allActual = concatMap (map fromIntegral . bcActual) cases
        allMedian = concatMap snd3 evaluated
        snd3 (_, medians, _, _) = medians
        rmseAll = rmse allActual allMedian
        maseAll = mase 1 allActual allMedian
        brierAll =
            brier
                [probability | (_, _, probability, _) <- evaluated]
                [shortfall | (_, _, _, shortfall) <- evaluated]
        pinballAll =
            case zip allMedian allActual of
                [] -> 0
                pairs ->
                    sum [pinball 0.5 q y | (q, y) <- pairs]
                        / fromIntegral (length pairs)
        evaluate backtestCase =
            let
                spec = bcSpec backtestCase
                view =
                    cashFlowForecast
                        spec
                        (bcOpening backtestCase)
                        Nothing
                        (bcTraining backtestCase)
                        (bcItems backtestCase)
                        (bcScheduled backtestCase)
                actual = map fromIntegral (bcActual backtestCase)
                medians =
                    if cfvProbabilistic view
                        then map (fromIntegral . qMedian . snd) (cfvBands view)
                        else map (fromIntegral . snd) (cfvBaseline view)
                baseline = map (fromIntegral . snd) (cfvBaseline view)
                intervals80 =
                    [ case [interval | interval@(level, _, _) <- qIntervals quantiles, level == 4 / 5] of
                        (_, lo, hi) : _ -> (fromIntegral lo, fromIntegral hi)
                        [] -> (fromIntegral (qMedian quantiles), fromIntegral (qMedian quantiles))
                    | (_, quantiles) <- cfvBands view
                    ]
                finalActual = fromMaybe 0 (lastMaybe actual)
                crps = case fitDiscreteSurvival (bcTraining backtestCase) of
                    Right model
                        | cfvProbabilistic view ->
                            crpsSamples
                                ( mapMaybe
                                    (fmap (fromIntegral . snd) . unsnoc)
                                    ( simulate
                                        spec
                                        (bcOpening backtestCase)
                                        model
                                        (bcItems backtestCase)
                                        (bcScheduled backtestCase)
                                    )
                                )
                                finalActual
                    _ -> 0
                result =
                    BacktestCaseResult {
                        bcrOrigin = bcOrigin backtestCase
                        , bcrMae = mae actual medians
                        , bcrBaselineMae = mae actual baseline
                        , bcrCrps = crps
                        , bcrCoverage = coverage intervals80 actual
                        , bcrProbabilistic = cfvProbabilistic view
                        }
                shortfallActual =
                    any (<= minor (fsFloor spec)) (bcActual backtestCase)
            in
                ( result
                , medians
                , lrShortfallProbability (cfvLiquidity view)
                , shortfallActual
                )
        lastMaybe = fmap snd . unsnoc
