{- | 予算と実績の差異（設計書 6.24.5、FR-MGT-005）。

金額は通常残高側を正とする（収益は貸方、費用・資産は借方が正）。
予算セルも同じ約束で読む。差異は実績−予算、差異率は差異／予算、
達成率は実績／予算で、予算が0の行では比率を作らない。差異の
好ましさは区分で決める（収益は増が好ましく、費用は増が好ましく
ない）。全体の達成率は符号付き単純合計では作らず、区分別に集計する。

実績は確定仕訳（任意で下書きも）の明細を、勘定科目 × 期間（年月）×
分析軸の割当で集計する。税区分は予算セルの割当に含めない。予算に
ないセルの実績も予算0の行として漏らさない。累計・残予算・着地
見込み（累計実績＋残期間の予算）・前年同月の実績を併せて持つ。
-}
module Query.BudgetVarianceView
    ( BudgetVarianceView (..)
    , BudgetVarianceRow (..)
    , BudgetCategoryTotal (..)
    , VarianceFavorability (..)
    , budgetVarianceView
    , categoryTotals
    , favorabilityOf
    , normalSideAmount
    )
where

import Query.BudgetVarianceView.Actual
import Query.BudgetVarianceView.Projection
import Query.BudgetVarianceView.Row

