-- | 多状態モデルと競合リスク：経過期間の帯・決済・貸倒れの間の遷移
module Query.AdvancedForecast.Transition
    ( SettlementState (..)
    , TransitionCount (..)
    , transitionMatrix
    , competingRisksCif
    , AbsorbingAnalysis (..)
    , absorbingAnalysis
    )
where

import Query.Linear
    ( invertMatrix
    , multiplyMatrix
    )


-- 多状態モデル ---------------------------------------------------------------

-- | 決済状態：経過期間の帯ごとの未決済、決済、貸倒れ（吸収状態）。
data SettlementState
    = OpenBand Int
    | SettledState
    | WrittenOffState
    deriving stock (Eq, Ord, Show)


data TransitionCount = TransitionCount {
    tcFrom :: SettlementState
    , tcTo :: SettlementState
    , tcCount :: Int
    }
    deriving stock (Eq, Show)


{- | 遷移の数え上げから遷移確率行列を作る。
行は帯0..n-1、列は帯0..n-1・決済・貸倒れ。観測のない行は零行。
-}
transitionMatrix :: Int -> [TransitionCount] -> [[Double]]
transitionMatrix bands counts =
    [row band | band <- [0 .. bands - 1]]
    where
        row band =
            let
                destinations =
                    [OpenBand b | b <- [0 .. bands - 1]]
                        <> [SettledState, WrittenOffState]
                cell to =
                    fromIntegral
                        ( sum
                            [ tcCount c
                            | c <- counts
                            , tcFrom c == OpenBand band
                            , tcTo c == to
                            ]
                        )
                cells = map cell destinations
                total = sum cells
            in
                if total <= 0
                    then replicate (bands + 2) 0
                    else map (/ total) cells


{- | 競合リスクの累積発生関数（Aalen–Johansen）。

入力は期間ごとの原因別ハザード @(決済, 貸倒れ)@。出力は
@(期間, 決済の累積発生, 貸倒れの累積発生, 生存)@ で、合計は1。
ハザードが範囲外（負・合計が1超）の入力は空を返す（黙って直さない）。
-}
competingRisksCif :: [(Double, Double)] -> [(Int, Double, Double, Double)]
competingRisksCif hazards
    | any invalid hazards = []
    | otherwise = go 1 1 0 0 hazards
    where
        invalid (settled, writtenOff) =
            settled < 0 || writtenOff < 0 || settled + writtenOff > 1
        go _ _ _ _ [] = []
        go t survival cifSettled cifWrittenOff ((hs, hw) : rest) =
            let
                cifSettled' = cifSettled + survival * hs
                cifWrittenOff' = cifWrittenOff + survival * hw
                survival' = survival * (1 - hs - hw)
            in
                (t, cifSettled', cifWrittenOff', survival')
                    : go (t + 1) survival' cifSettled' cifWrittenOff' rest


data AbsorbingAnalysis = AbsorbingAnalysis {
    aaFundamental :: [[Double]]
    , -- \^ 基本行列 N=(I-Q)^-1。
      aaAbsorption :: [[Double]]
    -- ^ 吸収確率 B = NR（列は決済・貸倒れ）。
    , aaExpectedSojourn :: [Double]
    -- ^ 各帯から吸収までの期待期間（N の行和）。
    }
    deriving stock (Eq, Show)


{- | 吸収マルコフ連鎖の分析。Q は一時的状態間の遷移、R は吸収への遷移。
吸収しない（I-Q が特異）場合は 'Nothing'。
-}
absorbingAnalysis :: [[Double]] -> [[Double]] -> Maybe AbsorbingAnalysis
absorbingAnalysis q r = do
    fundamental <- invertMatrix (subtractMatrix (identity (length q)) q)
    let
        absorption = multiplyMatrix fundamental r
    pure
        AbsorbingAnalysis {
            aaFundamental = fundamental
            , aaAbsorption = absorption
            , aaExpectedSojourn = map sum fundamental
            }
    where
        identity n =
            [ [if i == j then 1 else 0 | j <- [0 .. n - 1]]
            | i <- [0 .. n - 1]
            ]
        subtractMatrix = zipWith (zipWith (-))
