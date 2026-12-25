-- | 資金繰り予測の計算の条件（設計書 6.24.7.7）：期間・模擬の回数・乱数の種・残高の下限。
module Query.ManagementView.ForecastSetting
    ( ForecastSetting (..)
    , defaultForecastSetting
    , isUsableSetting
    )
where

import Data.Word (Word64)


data ForecastSetting = ForecastSetting {
    settingWeeks :: Int
    , settingRuns :: Maybe Int
    -- ^ 省けば、明細の件数に応じて決める
    , settingSeed :: Word64
    , settingFloor :: Integer
    -- ^ この額（円）以下になることを資金不足と数える
    }
    deriving stock (Eq, Show)


defaultForecastSetting :: ForecastSetting
defaultForecastSetting = ForecastSetting 12 Nothing 20261220 0


-- | 計算が終わる範囲か（2 年先まで、10 万回まで）。
isUsableSetting :: ForecastSetting -> Bool
isUsableSetting setting =
    settingWeeks setting >= 1
        && settingWeeks setting <= 104
        && all (\runs -> runs >= 1 && runs <= 100000) (settingRuns setting)
