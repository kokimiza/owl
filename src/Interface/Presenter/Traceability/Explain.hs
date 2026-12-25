{- | 説明系の照会の表示（@owl trace@・@owl graph@・@owl explain@、設計書 11.4・要件定義 17.4〜17.7）。

概要から詳細へ：見出し、関係の木または構成要素、由来の経路、不足している根拠の順に示す。
状態は語で示し、既出ノードと省略件数を明示する（FR-GRP-007・009）。
文言はすべて 'Interface.Catalog.Traceability.Explain' から引く（UX-019）。
-}
module Interface.Presenter.Traceability.Explain
    ( ExplainSubject (..)
    , ExplainRow (..)
    , presentExplainRows
    , presentTraceTree
    , presentEntityExplanation
    , presentBalanceExplanation
    , presentDecisionExplanation
    , presentFigureExplanation
    , presentItemExplanation
    , presentTraceError
    , displayNode
    , kindWord
    , statusWord
    , labelText
    )
where

import Interface.Presenter.Traceability.Explain.Display
import Interface.Presenter.Traceability.Explain.Failure
import Interface.Presenter.Traceability.Explain.Reason
import Interface.Presenter.Traceability.Explain.Subject
import Interface.Presenter.Traceability.Explain.Word

