{- | 資金繰り予測の高度なモデル（設計書 6.24.7.3・6.24.7.5）。

学術的根拠と実装の対応：

* 多状態モデル・競合リスク：離散時間の原因別ハザードから
  Aalen–Johansen 型の累積発生関数（Aalen & Johansen 1978;
  Therneau, Crowson & Atkinson 2016 の行列積による定式化）。
  経過期間の帯を状態とする吸収マルコフ連鎖は
  Cyert, Davidson & Thompson (1962) の売掛金分析、
  Tangsucheeva & Prabhu (2014) の経過期間マルコフ連鎖に従い、
  基本行列 N=(I-Q)^-1 と吸収確率 B=NR を求める。
* 階層ベイズ：取引先の変量効果 @b_i ~ N(0, σ²)@ を持つ
  補対数対数（grouped proportional hazards）の離散時間生存モデル
  （Saini et al. 2024; Bilyk 2025 式3.1〜3.7; Prentice & Gloeckler 1978）。
  部分プーリングにより、学習件数の少ない取引先の効果は全体へ縮む。
  事後分布は決定的シードの Metropolis-within-Gibbs で標本化する
  （再現性は 6.24.7.7）。
* BSTS：Scott & Varian (2014) のベイズ構造時系列
  （局所線形トレンド＋季節成分の状態空間モデル、カルマンフィルタ）。
  分散パラメータはカルマン尤度の格子探索、予測分布は状態の
  不確実性と観測ノイズを含むシミュレーションで得る。
  スパイク・アンド・スラブによる説明変数選択は未実装（残り）。
* 不定期の入出金：複合ポアソン過程の頻度・金額の推定。

いずれも帳簿に記録しない純粋関数で、採用は検証で基準より
改善した場合だけ（DEC-035、'adoptIfImproves'）。
-}
module Query.AdvancedForecast
    ( -- * 多状態モデル・競合リスク
      SettlementState (..)
    , TransitionCount (..)
    , transitionMatrix
    , competingRisksCif
    , AbsorbingAnalysis (..)
    , absorbingAnalysis
    , invertMatrix

      -- * 部分決済
    , PartialPaymentSummary (..)
    , partialPaymentSummary

      -- * 階層ベイズ
    , GroupObservation (..)
    , HierarchicalHazardFit (..)
    , fitHierarchicalHazard

      -- * BSTS
    , BstsSpec (..)
    , BstsForecast (..)
    , fitBsts

      -- * 複合ポアソン
    , CompoundPoissonEstimate (..)
    , estimateCompoundPoisson
    )
where

import Query.AdvancedForecast.Bsts
import Query.AdvancedForecast.CompoundPoisson
import Query.AdvancedForecast.Hierarchical
import Query.AdvancedForecast.PartialPayment
import Query.AdvancedForecast.Transition
import Query.Linear (invertMatrix)

