-- | 部分決済の割合の要約
module Query.AdvancedForecast.PartialPayment
    ( PartialPaymentSummary (..)
    , partialPaymentSummary
    )
where

import Data.List (sort)

import Query.AdvancedForecast.Quantile


-- 部分決済 -------------------------------------------------------------------

data PartialPaymentSummary = PartialPaymentSummary {
    ppsCount :: Int
    , ppsMean :: Double
    , ppsMedian :: Double
    , ppsLowerQuartile :: Double
    , ppsUpperQuartile :: Double
    }
    deriving stock (Eq, Show)


-- | 部分決済の金額比率（0..1）の分布の要約。範囲外は除く。
partialPaymentSummary :: [Double] -> Maybe PartialPaymentSummary
partialPaymentSummary ratios =
    case sort (filter (\r -> 0 <= r && r <= 1) ratios) of
        [] -> Nothing
        sorted ->
            Just
                PartialPaymentSummary {
                    ppsCount = length sorted
                    , ppsMean = sum sorted / fromIntegral (length sorted)
                    , ppsMedian = quantile sorted 0.5
                    , ppsLowerQuartile = quantile sorted 0.25
                    , ppsUpperQuartile = quantile sorted 0.75
                    }
