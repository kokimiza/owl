-- | 不定期の入出金：複合ポアソン過程の頻度と金額
module Query.AdvancedForecast.CompoundPoisson
    ( CompoundPoissonEstimate (..)
    , estimateCompoundPoisson
    )
where


-- 複合ポアソン ---------------------------------------------------------------

data CompoundPoissonEstimate = CompoundPoissonEstimate {
    cpRate :: Double
    , -- \^ 期間あたりの発生頻度 ν。
      cpAmountMean :: Double
    , cpAmountVariance :: Double
    , cpPeriodMean :: Double
    -- ^ 期間合計の平均 ν・E[Y]。
    , cpPeriodVariance :: Double
    -- ^ 期間合計の分散 ν・E[Y²]。
    }
    deriving stock (Eq, Show)


estimateCompoundPoisson
    :: [Int] -> [Double] -> Maybe CompoundPoissonEstimate
estimateCompoundPoisson counts amounts
    | null counts || null amounts = Nothing
    | otherwise =
        let
            rate =
                fromIntegral (sum counts) / fromIntegral (length counts)
            amountMean = sum amounts / fromIntegral (length amounts)
            amountSecondMoment =
                sum [a * a | a <- amounts] / fromIntegral (length amounts)
        in
            Just
                CompoundPoissonEstimate {
                    cpRate = rate
                    , cpAmountMean = amountMean
                    , cpAmountVariance =
                        amountSecondMoment - amountMean * amountMean
                    , cpPeriodMean = rate * amountMean
                    , cpPeriodVariance = rate * amountSecondMoment
                    }
