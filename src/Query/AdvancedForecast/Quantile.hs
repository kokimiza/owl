-- | 標本の分位点
module Query.AdvancedForecast.Quantile
    ( quantile
    )
where

import Data.List ((!?))
import Data.Maybe (fromMaybe)


quantile :: [Double] -> Double -> Double
quantile sorted p =
    case sorted of
        [] -> 0
        _ ->
            let
                index =
                    max
                        0
                        ( min
                            (length sorted - 1)
                            (round (p * fromIntegral (length sorted - 1)))
                        )
            in
                fromMaybe 0 (sorted !? index)
