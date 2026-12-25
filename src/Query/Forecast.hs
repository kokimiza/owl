{- | 確率的資金繰り予測（設計書 6.24.7、FR-MGT-007・009・012〜014）。

予測は Query の純粋な計算で、帳簿に記録しない。乱数は 'ForecastSpec' の
シードから作る SplitMix64 で生成し、時計・実行環境に依存しない（再現性）。
点推定だけを出さず、中央値と予測区間・資金不足の確率とそのモンテカルロ
誤差を併せて示す。学習データが不足するときは確率的な予測を出さず、
期日ベースの推計だけを返す。

決済時期は離散時間生存モデル（補対数対数リンク、person-period 形式の
二項 GLM を IRLS で推定）で扱い、打切り（未決済）を含める。
比較の基準として Kaplan–Meier 推定と期日ベースの推計を併せて示す。
新しいモデルは、バックテストで基準より改善した場合にだけ採用可能とする。
-}
module Query.Forecast
    ( -- * 入力
      SettlementObservation (..)
    , SettlementSegment (..)
    , DueBasis (..)
    , ForecastItem (..)
    , ScheduledFlow (..)
    , ForecastStep (..)
    , ForecastSpec (..)

      -- * 生存モデル
    , kaplanMeier
    , DiscreteSurvivalModel
    , fittedCoefficients
    , fittedObservations
    , fittedEvents
    , fittedLogLikelihood
    , ForecastError (..)
    , fitDiscreteSurvival
    , usesCovariates
    , hazardAt
    , survivalAt
    , survivalCurve
    , settleWithin
    , expectedDuration

      -- * 取引先・区分ごとのモデル
    , SettlementModels (..)
    , SparseHistory (..)
    , EstimateScope (..)
    , estimateFor
    , fitSettlementModels
    , minimumSettled

      -- * 予測
    , Quantiles (..)
    , LiquidityRisk (..)
    , Contribution (..)
    , FittedModelInfo (..)
    , ForecastWarning (..)
    , CashFlowForecastView (..)
    , cashFlowForecast
    , baselineForecast
    , expectedWithin

      -- * 評価指標とバックテスト
    , mae
    , rmse
    , mase
    , brier
    , crpsSamples
    , pinball
    , coverage
    , calibration
    , adoptIfImproves
    , BacktestCase (..)
    , BacktestCaseResult (..)
    , ForecastValidationView (..)
    , forecastValidation

      -- * 乱数（決定論的）
    , splitMixNext
    , uniform01
    , normal01
    )
where

import Query.Forecast.CashFlow
import Query.Forecast.Input
import Query.Forecast.Liquidity
import Query.Forecast.Metric
import Query.Forecast.Random
import Query.Forecast.Settlement
import Query.Forecast.Survival
import Query.Forecast.Validation

