{- | 説明系読み取りモデル：残高・判断・表示行・未消込の説明（設計書 6.13.5）。

金額だけでなく根拠を必ず含む：構成要素と寄与額、由来となった記録の識別子、
適用した方針・計算過程、取消・訂正された記録とその理由、記録した Tx。
根拠を辿れない部分は 'Gap' として明示する（FR-TRC-025）。
-}
module Query.Explanation
    ( Contribution (..)
    , BalanceGroupKey (..)
    , BalanceGroup (..)
    , BalanceExplanation (..)
    , explainBalance
    , DecisionExplanation (..)
    , explainDecision
    , FigureExplanation (..)
    , explainFigure
    , ItemSettlement (..)
    , ItemExplanation (..)
    , explainItem
    , EntityExplanation (..)
    , explainEntity
    )
where

import Query.Explanation.Balance
import Query.Explanation.Decision
import Query.Explanation.Entity
import Query.Explanation.Figure
import Query.Explanation.Item

