-- | 入力欄の候補（FR-MST-007）。使用中のものだけを出す。
module Query.MasterView.Suggestion
    ( suggestAccounts
    , suggestParents
    , suggestCounterparties
    , suggestOffices
    , startsWith
    , suggestJournalTemplates
    )
where

import Data.Foldable (toList)
import Data.Maybe (isNothing)
import Data.Text (Text)

import Data.Text qualified as T

import Domain.Book.Account (ChartState)
import Domain.Master.Counterparty (CounterpartyState)
import Domain.Master.JournalTemplate (JournalTemplateState)
import Domain.Master.Office (OfficeState)
import Query.MasterView.Chart
import Query.MasterView.Party
import Query.MasterView.Template


{- | 入力欄の候補（FR-MST-007）：転記できる使用中の科目のうち、コードか名称が @typed@ で始まるもの。
科目表と同じ順（会計要素別・親子・コード順）。@typed@ が空なら全部。補助科目と集計用の科目は出さない。
-}
suggestAccounts :: Text -> ChartState -> [ChartRow]
suggestAccounts typed =
    filter (\r -> postable r && chartActive r && startsWith typed [chartCode r, chartName r])
        . chartRows
    where
        postable r = case chartKind r of
            PostableAccount _ -> True
            _ -> False


-- | 親の科目の候補：使用中の集計用の科目。
suggestParents :: Text -> ChartState -> [ChartRow]
suggestParents typed =
    filter
        (\r -> chartKind r == SummaryAccount && chartActive r && startsWith typed [chartCode r, chartName r])
        . chartRows


-- | 取引先の候補：使用中の取引先のうち、名称か読みが @typed@ で始まるもの（読み順）。
suggestCounterparties :: Text -> CounterpartyState -> [CounterpartyRow]
suggestCounterparties typed =
    filter
        ( \c ->
            counterpartyRowActive c && startsWith typed (counterpartyRowName c : toList (counterpartyRowKana c))
        )
        . counterpartyView


-- | 拠点の候補：閉鎖していない拠点のうち、名称が @typed@ で始まるもの。
suggestOffices :: Text -> OfficeState -> [OfficeRow]
suggestOffices typed = filter (\o -> isNothing (officeClosedOn o) && startsWith typed [officeRowName o]) . officeView


-- | どれかが @typed@ で始まる（英字の大小は区別しない）。
startsWith :: Text -> [Text] -> Bool
startsWith typed = any ((T.toCaseFold typed `T.isPrefixOf`) . T.toCaseFold)


{- | 入力欄の候補（FR-MST-007）：使用中の仕訳辞書のうち、名称か検索語が @typed@ で始まるもの（名称順）。
@typed@ が空なら使用中の全部。
-}
suggestJournalTemplates :: Text -> ChartState -> JournalTemplateState -> [JournalTemplateRow]
suggestJournalTemplates typed chart =
    filter
        ( \row ->
            journalTemplateRowActive row
                && startsWith typed (journalTemplateRowName row : journalTemplateRowSearchTerms row)
        )
        . journalTemplateView chart
