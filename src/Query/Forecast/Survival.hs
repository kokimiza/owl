-- | 決済までの日数のモデル：Kaplan–Meier と、離散時間生存モデル
module Query.Forecast.Survival
    ( kaplanMeier
    , ForecastError (..)
    , DiscreteSurvivalModel (..)
    , fitDiscreteSurvival
    , usesCovariates
    , hazardAt
    , survivalAt
    , survivalCurve
    , settleWithin
    , expectedDuration
    )
where

import Control.DeepSeq (force)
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


-- | 同じ説明変数を持つ観測の集まり：期間ごとの、基底・未決済だった件数・その期間に決済した件数。
data RiskGroup = RiskGroup {
    groupCovariates :: [Double]
    , groupPeriods :: [([Double], Double, Double)]
    }


{- | person-period 形式へ展開して IRLS で推定する。打切りは決済なしの行として含める。

一件ずつの行を作らず、説明変数と期間ごとの件数にまとめる（二項分布の尤度は同じ）。
-}
fitDiscreteSurvival
    :: [SettlementObservation] -> Either ForecastError DiscreteSurvivalModel
fitDiscreteSurvival observations
    | settledCount == 0 = Left NoSettledObservations
    | otherwise = case irls covariates groups of
        Nothing -> Left SingularDesign
        Just coefficients ->
            Right
                DiscreteSurvivalModel {
                    fittedCoefficients = coefficients
                    , fittedObservations = length observations
                    , fittedEvents = settledCount
                    , fittedLogLikelihood = logLikelihood coefficients groups
                    , covariateCount = covariates
                    }
    where
        settledCount = length (filter soSettled observations)
        declared = maximum (0 : map (length . soCovariates) observations)
        -- 係数 1 つにつき決済が 10 件なければ、偶然の偏りに合わせてしまうので、説明変数を使わない
        covariates = if settledCount >= 10 * (4 + declared) then declared else 0
        pad xs = take covariates (xs <> repeat 0)
        groups =
            [ RiskGroup covariate (periodsOf endings)
            | (covariate, endings) <- Map.toList byCovariates
            ]
        byCovariates =
            Map.fromListWith
                (Map.unionWith plus)
                [ (pad (soCovariates o), Map.singleton (max 1 (soDuration o)) (1, if soSettled o then 1 else 0))
                | o <- observations
                ]
        plus (n, d) (n', d') = (n + n', d + d')
        -- 期間 t に未決済だった件数は、t 以後に終わった観測の件数
        periodsOf :: Map.Map Int (Int, Int) -> [([Double], Double, Double)]
        periodsOf endings =
            [ (designRow t [], fromIntegral atRisk, fromIntegral settled)
            | (t, atRisk) <- zip [1 .. maximum (0 : Map.keys endings)] (scanl (-) total ended)
            , let
                (_, settled) = Map.findWithDefault (0, 0) t endings
            ]
            where
                total = sum (map fst (Map.elems endings))
                ended = [fst (Map.findWithDefault (0, 0) t endings) | t <- [1 ..]]


logLikelihood :: [Double] -> [RiskGroup] -> Double
logLikelihood coefficients groups =
    sum
        [ settled * log (max epsilon mu) + (atRisk - settled) * log (max epsilon (1 - mu))
        | group <- groups
        , let
            shift = dot (drop 4 coefficients) (groupCovariates group)
        , (basis, atRisk, settled) <- groupPeriods group
        , let
            mu = cloglog (dot coefficients basis + shift)
        ]
    where
        epsilon = 1e-12


cloglog :: Double -> Double
cloglog eta = 1 - exp (negate (exp (clamp eta)))
    where
        clamp = max (-30) . min 30


dot :: [Double] -> [Double] -> Double
dot xs ys = sum (zipWith (*) xs ys)


{- | IRLS（補対数対数リンク）。発散を避けるためリッジとステップ制限を付ける。

説明変数は集まりの中で同じなので、期間の基底（先頭は切片の 1）についてだけ足し込み、残りの行列はその和から作る。
足し込みは毎回評価し切る（遅延させると、件数とともに記憶域が膨らむ）。
-}
irls :: Int -> [RiskGroup] -> Maybe [Double]
irls covariates groups = go (replicate (4 + covariates) 0) (50 :: Int)
    where
        go beta 0 = Just beta
        go beta stepsLeft = do
            let
                (matrix, vector) = foldl' addGroup (replicate size (replicate size 0), replicate size 0) groups
                size = 4 + covariates
                addGroup (m, v) group =
                    let
                        (m', v') = contribution beta group
                    in
                        force (zipWith (zipWith (+)) m m', zipWith (+) v v')
                regularized =
                    [ [cell + (if i == j then 1e-6 else 0) | (j, cell) <- zip [0 :: Int ..] cells]
                    | (i, cells) <- zip [0 ..] matrix
                    ]
            solveLinear regularized vector >>= advance beta stepsLeft
        advance beta stepsLeft next
            | maximum (map abs (zipWith (-) next beta)) < 1e-9 = Just next
            | any (\x -> isNaN x || isInfinite x) next = Nothing
            | otherwise = go next (stepsLeft - 1)
        contribution beta group =
            let
                xs = groupCovariates group
                shift = dot (drop 4 beta) xs
                (basisMatrix, basisVector) = foldl' (addPeriod beta shift) (replicate 4 (replicate 4 0), replicate 4 0) (groupPeriods group)
                -- 切片の行：重みの和と基底ごとの重み付きの和
                firstRow = concat (take 1 basisMatrix)
                weightSum = sum (take 1 firstRow)
                responseSum = sum (take 1 basisVector)
            in
                ( [row <> map (first *) xs | row <- basisMatrix, first <- take 1 row]
                    <> [map (x *) firstRow <> map ((x * weightSum) *) xs | x <- xs]
                , basisVector <> map (* responseSum) xs
                )
        addPeriod beta shift (matrix, vector) (basis, atRisk, settled) =
            let
                eta = dot beta basis + shift
                bounded = max (-30) (min 30 eta)
                mu = cloglog eta
                -- dμ/dη = exp(η - exp(η))
                dmu = exp (bounded - exp bounded)
                weight = atRisk * dmu * dmu / max 1e-10 (mu * (1 - mu))
                response = weight * (eta + (settled / atRisk - mu) / max 1e-10 dmu)
            in
                force
                    ( zipWith (\b cells -> zipWith (\cell b' -> cell + weight * b * b') cells basis) basis matrix
                    , zipWith (\b v -> v + response * b) basis vector
                    )


-- | 説明変数の違いも推定に入れたか。
usesCovariates :: DiscreteSurvivalModel -> Bool
usesCovariates = (> 0) . covariateCount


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
