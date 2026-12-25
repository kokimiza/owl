-- | 決済までの日数のモデル：Kaplan–Meier と、離散時間生存モデル
module Query.Forecast.Survival
    ( kaplanMeier
    , ForecastError (..)
    , DiscreteSurvivalModel (..)
    , baselineBasis
    , designRow
    , fitDiscreteSurvival
    , logLikelihood
    , cloglog
    , dot
    , irls
    , hazardAt
    , survivalAt
    , survivalCurve
    , settleWithin
    , expectedDuration
    )
where

import Data.Containers.ListUtils (nubOrd)
import Data.List (sort, sortOn)
import Data.Text (Text)

import Data.Map.Strict qualified as Map

import Query.Forecast.Input
import Query.Linear (solveLinear)


-- Kaplan–Meier --------------------------------------------------------------

{- | Kaplan–Meier 推定 @Ŝ(t) = Π (1 - d_i / n_i)@。

打切りは、その時点の直前まで観測されていた件数に含める。
決済のあった時点ごとに @(t, S(t))@ を返す。
-}
kaplanMeier :: [SettlementObservation] -> [(Int, Double)]
kaplanMeier observations =
    go 1 (sortOn (\(t, _, _) -> t) eventTimes)
    where
        eventTimes =
            [ (t, length settledAt, atRisk t)
            | t <- distinct [soDuration o | o <- observations, soSettled o]
            , let
                settledAt = [o | o <- observations, soSettled o, soDuration o == t]
            ]
        atRisk t = length [o | o <- observations, soDuration o >= t]
        distinct = nubOrd . sort
        go _ [] = []
        go survival ((t, d, n) : rest) =
            let
                survival' = survival * (1 - fromIntegral d / fromIntegral n)
            in
                (t, survival') : go survival' rest


-- 離散時間生存モデル --------------------------------------------------------

data ForecastError
    = NoSettledObservations
    | SingularDesign
    | InvalidSpec Text
    deriving stock (Eq, Show)


{- | 補対数対数リンクの離散時間生存モデル。

@λ(t|x) = 1 - exp(-exp(η))@、@η = γ0 + Σ γm Bm(t) + βᵀx@。
基準ハザードの基底は @log t@ の自然スプライン（3 自由度）で近似する。
推定は person-period 形式の二項 GLM の IRLS（リッジ正則化付き）。
-}
data DiscreteSurvivalModel = DiscreteSurvivalModel {
    fittedCoefficients :: [Double]
    , fittedObservations :: Int
    , fittedEvents :: Int
    , fittedLogLikelihood :: Double
    , covariateCount :: Int
    }
    deriving stock (Eq, Show)


-- | 基準ハザードの基底（log t の自然スプライン、結節点は固定）。
baselineBasis :: Int -> [Double]
baselineBasis t =
    let
        u = log (fromIntegral (max 1 t))
        hinge knot = max 0 (u - knot) ^ (3 :: Int)
        -- 自然スプラインの基底（結節点 1・2・3・4）。d_k の分母は最右の結節点との差
        d knot = (hinge knot - hinge 4) / (4 - knot)
    in
        [u, d 1 - d 3, d 2 - d 3]


designRow :: Int -> [Double] -> [Double]
designRow t covariates = 1 : baselineBasis t <> covariates


-- | person-period 形式へ展開して IRLS で推定する。打切りは決済なしの行として含める。
fitDiscreteSurvival
    :: [SettlementObservation] -> Either ForecastError DiscreteSurvivalModel
fitDiscreteSurvival observations
    | settledCount == 0 = Left NoSettledObservations
    | otherwise = case irls rows dimension of
        Nothing -> Left SingularDesign
        Just coefficients ->
            Right
                DiscreteSurvivalModel {
                    fittedCoefficients = coefficients
                    , fittedObservations = length observations
                    , fittedEvents = settledCount
                    , fittedLogLikelihood = logLikelihood coefficients rows
                    , covariateCount = covariates
                    }
    where
        settledCount = length (filter soSettled observations)
        covariates = maximum (0 : map (length . soCovariates) observations)
        dimension = 4 + covariates
        -- person-period 行は (期間・共変量・結果) で集約し、重み付きで推定する
        rows =
            [ (designRow t observed, y, fromIntegral count)
            | ((t, observed, y), count) <-
                Map.toList $
                    Map.fromListWith
                        (+)
                        [ ((t, pad (soCovariates o), y), 1 :: Int)
                        | o <- observations
                        , t <- [1 .. max 1 (soDuration o)]
                        , let
                            y = if soSettled o && t == soDuration o then 1 else 0
                        ]
            ]
        pad xs = take covariates (xs <> repeat 0)


logLikelihood :: [Double] -> [([Double], Double, Double)] -> Double
logLikelihood coefficients rows =
    sum
        [ count * (y * log (max epsilon mu) + (1 - y) * log (max epsilon (1 - mu)))
        | (row, y, count) <- rows
        , let
            mu = cloglog (dot coefficients row)
        ]
    where
        epsilon = 1e-12


cloglog :: Double -> Double
cloglog eta = 1 - exp (negate (exp (clamp eta)))
    where
        clamp = max (-30) . min 30


dot :: [Double] -> [Double] -> Double
dot xs ys = sum (zipWith (*) xs ys)


-- | IRLS（補対数対数リンク）。発散を避けるためリッジとステップ制限を付ける。
irls :: [([Double], Double, Double)] -> Int -> Maybe [Double]
irls rows dimension = go (replicate dimension 0) (50 :: Int)
    where
        go beta 0 = Just beta
        go beta stepsLeft =
            let
                (xtwx, xtwz) = foldl' accumulate (zeroMatrix, replicate dimension 0) rows
                accumulate (matrix, vector) (row, y, count) =
                    let
                        eta = dot beta row
                        mu = cloglog eta
                        -- dμ/dη = exp(η - exp(η))
                        dmu = exp (clampEta eta - exp (clampEta eta))
                        variance = max 1e-10 (mu * (1 - mu))
                        weight = count * dmu * dmu / variance
                        z = eta + (y - mu) / max 1e-10 dmu
                    in
                        ( addOuter weight row matrix
                        , zipWith (+) vector (map (\x -> weight * x * z) row)
                        )
                clampEta = max (-30) . min 30
                zeroMatrix = replicate dimension (replicate dimension 0)
                addOuter weight row matrix =
                    [ [ cell + weight * xi * xj
                      | (cell, xj) <- zip cells row
                      ]
                    | (cells, xi) <- zip matrix row
                    ]
                ridge = 1e-6
                regularized =
                    [ [ cell + (if i == j then ridge else 0)
                      | (j, cell) <- zip [0 :: Int ..] cells
                      ]
                    | (i, cells) <- zip [0 :: Int ..] xtwx
                    ]
            in
                case solveLinear regularized xtwz of
                    Nothing -> Nothing
                    Just next
                        | maximum (map abs (zipWith (-) next beta)) < 1e-9 -> Just next
                        | any (\x -> isNaN x || isInfinite x) next -> Nothing
                        | otherwise -> go next (stepsLeft - 1)


hazardAt :: DiscreteSurvivalModel -> Int -> [Double] -> Double
hazardAt model t covariates =
    cloglog (dot (fittedCoefficients model) (designRow t (pad covariates)))
    where
        pad xs = take (covariateCount model) (xs <> repeat 0)


-- | @S(t) = Π_{s=1..t} (1 - λ(s))@。@S(0) = 1@。
survivalAt :: DiscreteSurvivalModel -> Int -> [Double] -> Double
survivalAt model t covariates =
    product [1 - hazardAt model s covariates | s <- [1 .. t]]


{- | @S(0), S(1), S(2), …@。前の期間までの積を引き継ぐので、続けて使うときは
期間ごとに 'survivalAt' を呼ぶより速い（値は同じ）。
-}
survivalCurve :: DiscreteSurvivalModel -> [Double] -> [Double]
survivalCurve model covariates = scanl (*) 1 [1 - hazardAt model s covariates | s <- [1 ..]]


-- | 既に @a@ 期間未決済の債権が、今後 @h@ 期間以内に決済される確率。
settleWithin :: DiscreteSurvivalModel -> Int -> Int -> [Double] -> Double
settleWithin model age horizon covariates
    | survivalAge <= 0 = 1
    | otherwise = clamp01 (1 - survivalAt model (age + horizon) covariates / survivalAge)
    where
        survivalAge = survivalAt model age covariates
        clamp01 = max 0 . min 1


-- | 期待決済期間（上限までで打ち切る）。
expectedDuration :: DiscreteSurvivalModel -> Int -> [Double] -> Double
expectedDuration model limit covariates =
    sum
        [ fromIntegral t * hazardAt model t covariates * before
        | (t, before) <- zip [1 .. limit] (survivalCurve model covariates)
        ]
        + fromIntegral limit * survivalAt model limit covariates
