{- | 読み取りモデル：マスタの一覧（設計書 11.7・6.23、FR-MST-002、FR-MST-006）。

科目表は会計要素別に、親の下に子を一段深くしてコード順に並べ、補助科目は勘定科目の下に置く。
拠点は開設日順、取引先は読み（なければ名称）順。今の状態の一覧で、過去の時点の問いには答えない。
-}
module Query.MasterView
    ( ChartSection (..)
    , ChartRow (..)
    , ChartRowKind (..)
    , chartView
    , chartViewWithBalances
    , suggestAccounts
    , suggestParents
    , suggestCounterparties
    , suggestOffices
    , OfficeRow (..)
    , officeView
    , CounterpartyRow (..)
    , counterpartyView
    , TemplateLineRow (..)
    , JournalTemplateRow (..)
    , journalTemplateView
    , suggestJournalTemplates
    )
where

import Query.MasterView.Chart
import Query.MasterView.Party
import Query.MasterView.Suggestion
import Query.MasterView.Template

