-- | 期日ベースの推計と、確率的な資金繰りの予測
module Query.Forecast.CashFlow
    ( Contribution (..)
    , FittedModelInfo (..)
    , ForecastWarning (..)
    , CashFlowForecastView (..)
    , minimumSettled
    , baselineForecast
    , cashFlowForecast
    , simulate
    )
where

import Data.List (find, sortOn, transpose)
import Data.Map.Strict (Map)
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import Data.Time.Calendar (Day, addDays)

import Data.Map.Strict qualified as Map
import Data.Text qualified as T

import Domain.Shared.Money (Money (..), minor)
import Query.Forecast.Input
import Query.Forecast.Liquidity
import Query.Forecast.Random
import Query.Forecast.Survival


data Contribution = Contribution {
    contribLabel :: Text
    , contribExpectedAmount :: Double
    , contribItems :: Int
    }
    deriving stock (Eq, Show)


data FittedModelInfo = FittedModelInfo {
    fittedModelName :: Text
    , fittedParameters :: [Double]
    , fittedTrainingCount :: Int
    , fittedTrainingEvents :: Int
    , fittedKaplanMeier :: [(Int, Double)]
    }
    deriving stock (Eq, Show)


data ForecastWarning
    = InsufficientHistory Int
    | SparseCounterparty Text Int
    | ModelFitFailed Text
    deriving stock (Eq, Show)


data CashFlowForecastView = CashFlowForecastView {
    cfvSpec :: ForecastSpec
    , cfvOpening :: Money
    , cfvReconciled :: Maybe Day
    , cfvProbabilistic :: Bool
    , cfvBands :: [(Day, Quantiles)]
    , cfvBaseline :: [(Day, Integer)]
    , cfvLiquidity :: LiquidityRisk
    , cfvContributions :: [Contribution]
    , cfvFitted :: [FittedModelInfo]
    , cfvWarnings :: [ForecastWarning]
    }
    deriving stock (Eq, Show)


-- | 決済がこの件数未満なら確率的な予測を出さない（6.24.7.2 の既定）。
minimumSettled :: Int
minimumSettled = 20


{- | 期日ベースの確定的な推計（比較の基準）。

期日を過ぎた未決済は最初のステップに入れる。これは基準の推計であり、
確率的な予測の代わりにはしない。
-}
baselineForecast
    :: ForecastSpec -> Money -> [ForecastItem] -> [ScheduledFlow] -> [(Day, Integer)]
baselineForecast spec opening items scheduled =
    [ (addDays (fromIntegral (stepDays (fsStep spec) * step)) (fsOrigin spec), balanceAt step)
    | step <- [1 .. fsHorizon spec]
    ]
    where
        balanceAt step =
            minor opening
                + sum [fiAmount item | item <- items, max 1 (fiDueIn item) <= step]
                + sum [sfAmount flow | flow <- scheduled, sfStep flow <= step]


{- | 確率的資金繰り予測。

未決済の債権債務は決済時期の分布から引き、定期取引・予定を加えて
モンテカルロ法で統合する。同じ 'ForecastSpec' からは同じ結果になる。
-}
cashFlowForecast
    :: ForecastSpec
    -> Money
    -> Maybe Day
    -> [SettlementObservation]
    -> [ForecastItem]
    -> [ScheduledFlow]
    -> CashFlowForecastView
cashFlowForecast spec opening reconciled training items scheduled =
    CashFlowForecastView {
        cfvSpec = spec
        , cfvOpening = opening
        , cfvReconciled = reconciled
        , cfvProbabilistic = probabilistic
        , cfvBands = bands
        , cfvBaseline = baselineForecast spec opening items scheduled
        , cfvLiquidity = liquidity
        , cfvContributions = contributions
        , cfvFitted = fittedInfo
        , cfvWarnings = warnings
        }
    where
        settledCount = length (filter soSettled training)
        fitResult = fitDiscreteSurvival training
        probabilistic = settledCount >= minimumSettled && isRight fitResult
        isRight (Right _) = True
        isRight (Left _) = False
        warnings =
            [InsufficientHistory settledCount | settledCount < minimumSettled]
                <> [ ModelFitFailed (T.pack (show e))
                   | Left e <- [fitResult]
                   , settledCount >= minimumSettled
                   ]
                <> sparseWarnings
        sparseWarnings =
            [ SparseCounterparty name count
            | (name, count) <- Map.toList counterpartySettled
            , count < minimumSettled
            , name `elem` mapMaybe fiCounterparty items
            ]
        counterpartySettled :: Map Text Int
        counterpartySettled =
            Map.fromListWith
                (+)
                [ (name, 1)
                | o <- training
                , soSettled o
                , Just name <- [soCounterparty o]
                ]
        fittedInfo = case fitResult of
            Right model ->
                [ FittedModelInfo {
                    fittedModelName = fsModel spec
                    , fittedParameters = fittedCoefficients model
                    , fittedTrainingCount = fittedObservations model
                    , fittedTrainingEvents = fittedEvents model
                    , fittedKaplanMeier = kaplanMeier training
                    }
                ]
            Left _ -> []
        paths = case (probabilistic, fitResult) of
            (True, Right model) -> simulate spec opening model items scheduled
            _ -> []
        bands
            | probabilistic =
                [ ( addDays (fromIntegral (stepDays (fsStep spec) * step)) (fsOrigin spec)
                  , quantilesOf (fsLevels spec) balances
                  )
                | (step, balances) <- zip [1 ..] (transpose paths)
                ]
            | otherwise = []
        liquidity
            | probabilistic = liquidityRisk spec paths
            | otherwise = emptyLiquidity (fsLevels spec)
        contributions =
            [ Contribution "open-items" expectedOpen (length items)
            , Contribution "scheduled" (fromIntegral scheduledTotal) (length scheduled)
            ]
        expectedOpen = case fitResult of
            Right model ->
                sum
                    [ fromIntegral (fiAmount item)
                        * settleWithin
                            model
                            (fiAge item)
                            (max 0 (fsHorizon spec * stepDays (fsStep spec) - fiStartsIn item))
                            (fiCovariates item)
                    | item <- items
                    ]
            Left _ -> 0
        scheduledTotal =
            sum [sfAmount flow | flow <- scheduled, sfStep flow <= fsHorizon spec]


{- | 経路の生成。債権債務ごと・経路ごとにシードを分け、識別子の順で固定する。

決済までの日数は、債権債務が立つ日から、条件付き分布 @P(T = t | T > a)@ から逆関数法で引き、
ステップへ切り上げる。期間内に決済しない経路では入出金しない。
-}
simulate
    :: ForecastSpec
    -> Money
    -> DiscreteSurvivalModel
    -> [ForecastItem]
    -> [ScheduledFlow]
    -> [[Integer]]
simulate spec opening model items scheduled =
    [pathFor run | run <- [0 .. runs - 1]]
    where
        runs = max 1 (fsRuns spec)
        horizon = fsHorizon spec
        daysPerStep = stepDays (fsStep spec)
        sortedItems = sortOn fiId items
        itemOf (item, _, _) = item
        scheduledByStep :: Map Int Integer
        scheduledByStep =
            Map.fromListWith
                (+)
                [(sfStep flow, sfAmount flow) | flow <- scheduled, sfStep flow <= horizon]
        pathFor run =
            let
                flows :: Map Int Integer
                flows =
                    Map.fromListWith
                        (+)
                        ( Map.toList scheduledByStep
                            <> [ (step, fiAmount (itemOf curve))
                               | (index, curve) <- zip [0 :: Int ..] curves
                               , Just step <- [settlementStep run index curve]
                               ]
                        )
                stepBalances =
                    scanl1
                        (+)
                        [ Map.findWithDefault 0 step flows
                        | step <- [1 .. horizon]
                        ]
            in
                map (minor opening +) stepBalances
        -- 債権債務ごとに、生存曲線とその日が入るステップを一度だけ作る（経路ごとに再計算しない）
        curves =
            [ ( item
              , survivalAt model (fiAge item) (fiCovariates item)
              , [ (survival, (fiStartsIn item + t + daysPerStep - 1) `div` daysPerStep)
                | (t, survival) <-
                    zip
                        [1 .. horizon * daysPerStep - fiStartsIn item]
                        (drop (fiAge item + 1) (survivalCurve model (fiCovariates item)))
                ]
              )
            | item <- sortedItems
            ]
        settlementStep run index (_item, survivalAge, curve) =
            let
                seed =
                    fsSeed spec
                        + fromIntegral run * 0x100000001B3
                        + fromIntegral index * 0x9E3779B97F4A7C15
                (u, _) = uniform01 seed
                -- 条件付き分布の逆関数：S(a+t)/S(a) <= 1-u となる最小の t
                target = (1 - u) * survivalAge
            in
                snd <$> find ((<= target) . fst) curve
