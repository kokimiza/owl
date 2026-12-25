-- | 階層ベイズ：取引先の変量効果を持つ離散時間生存モデル
module Query.AdvancedForecast.Hierarchical
    ( GroupObservation (..)
    , HierarchicalHazardFit (..)
    , fitHierarchicalHazard
    , normalLogPdf
    )
where

import Data.List ((!?))
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Word (Word64)

import Data.Map.Strict qualified as Map

import Query.Forecast (normal01, uniform01)


-- 階層ベイズ -----------------------------------------------------------------

-- | person-period 形式の観測：群（取引先）・期間・その期間に決済したか・共変量。
data GroupObservation = GroupObservation {
    goGroup :: Text
    , goPeriod :: Int
    , goEvent :: Bool
    , goCovariates :: [Double]
    }
    deriving stock (Eq, Show)


data HierarchicalHazardFit = HierarchicalHazardFit {
    hhIntercept :: Double
    , -- \^ 全体の切片（事後平均）。
      hhGroupEffects :: [(Text, Double)]
    -- ^ 群ごとの変量効果 b_i（事後平均、部分プーリング済み）。
    , hhSigma :: Double
    -- ^ 変量効果の標準偏差 σ（事後平均）。
    , hhCovariateEffects :: [Double]
    , hhDraws :: Int
    }
    deriving stock (Eq, Show)


{- | 階層ベイズ離散時間ハザードの推定。

モデル：@cloglog λ = α + b_i + βᵀx@、@b_i ~ N(0, σ²)@、
事前分布 @α, β ~ N(0, 2²)@、@σ ~ Half-Normal(0, 1)@。
Metropolis-within-Gibbs（ランダムウォーク提案）で標本化し、
前半を burn-in として捨てる。同じシード・同じ入力では同じ結果。
-}
fitHierarchicalHazard
    :: Word64 -> Int -> [GroupObservation] -> Maybe HierarchicalHazardFit
fitHierarchicalHazard seed iterations observations
    | null observations || iterations < 10 = Nothing
    | otherwise =
        let
            groups =
                Map.keys
                    (Map.fromList [(goGroup o, ()) | o <- observations])
            groupIndex =
                Map.fromList (zip groups [0 ..])
            covariateCount =
                maximum (0 : map (length . goCovariates) observations)
            -- パラメータ: [α, b_1..b_G, β_1..β_K, log σ]
            dimension = 1 + length groups + covariateCount + 1
            initial = replicate dimension 0
            logPosterior params =
                let
                    alpha = head' params
                    effects = take (length groups) (drop 1 params)
                    betas = take covariateCount (drop (1 + length groups) params)
                    sigma = exp (last' params)
                    priorAlpha = normalLogPdf 0 2 alpha
                    priorEffects =
                        sum [normalLogPdf 0 sigma b | b <- effects]
                    priorBetas = sum [normalLogPdf 0 2 b | b <- betas]
                    priorSigma =
                        -- Half-Normal(0,1) on σ, Jacobian for log σ
                        negate (sigma * sigma / 2) + log sigma
                    likelihood =
                        sum
                            [ observationLogLik alpha effects betas o
                            | o <- observations
                            ]
                in
                    priorAlpha + priorEffects + priorBetas + priorSigma + likelihood
            observationLogLik alpha effects betas o =
                let
                    effect =
                        maybe 0 (\i -> fromMaybe 0 (effects !? i)) (Map.lookup (goGroup o) groupIndex)
                    eta =
                        alpha
                            + effect
                            + sum (zipWith (*) betas (goCovariates o))
                    hazard = 1 - exp (negate (exp eta))
                in
                    if goEvent o
                        then log (max 1e-12 hazard)
                        else negate (exp eta)
            step (params, currentLogPost, rng) (_ :: Int) =
                foldl'
                    (updateCoordinate logPosterior)
                    (params, currentLogPost, rng)
                    [0 .. dimension - 1]
            updateCoordinate logPost (params, current, rng) coordinate =
                let
                    (noise, rng1) = normal01 rng
                    proposalScale = 0.15
                    proposed =
                        [ if i == coordinate
                            then value + proposalScale * noise
                            else value
                        | (i, value) <- zip [0 ..] params
                        ]
                    proposedLogPost = logPost proposed
                    (u, rng2) = uniform01 rng1
                in
                    if log (max 1e-12 u) < proposedLogPost - current
                        then (proposed, proposedLogPost, rng2)
                        else (params, current, rng2)
            burnIn = iterations `div` 2
            (_, _, rngAfterBurn) =
                foldl' step (initial, logPosterior initial, seed) [1 .. burnIn]
            collect (params, current, rng, collected) _ =
                let
                    (params', current', rng') = step (params, current, rng) (0 :: Int)
                in
                    (params', current', rng', params' : collected)
            (_, _, _, samplesRev) =
                foldl'
                    collect
                    (initial, logPosterior initial, rngAfterBurn, [])
                    [1 .. iterations - burnIn]
            samples = reverse samplesRev
            meanOf index =
                sum [fromMaybe 0 (params !? index) | params <- samples]
                    / fromIntegral (length samples)
        in
            Just
                HierarchicalHazardFit {
                    hhIntercept = meanOf 0
                    , hhGroupEffects =
                        [ (group, meanOf (1 + i))
                        | (i, group) <- zip [0 ..] groups
                        ]
                    , hhSigma =
                        sum [exp (last' params) | params <- samples]
                            / fromIntegral (length samples)
                    , hhCovariateEffects =
                        [ meanOf (1 + length groups + i)
                        | i <- [0 .. covariateCount - 1]
                        ]
                    , hhDraws = length samples
                    }
    where
        head' (x : _) = x
        head' [] = 0
        last' [] = 0
        last' [x] = x
        last' (_ : xs) = last' xs


normalLogPdf :: Double -> Double -> Double -> Double
normalLogPdf mean sd x =
    negate (log sd) - ((x - mean) ^ (2 :: Int)) / (2 * sd * sd)
