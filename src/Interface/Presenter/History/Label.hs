{- | ラベルの表示（@owl label@、設計書 6.14.1）。

別の系列で同じ名前が付いたラベルは、すべての Tx を示し、参照に使えないことを知らせる。
-}
module Interface.Presenter.History.Label
    ( presentAttached
    , presentLabels
    )
where

import Data.Text (Text)

import Application.Port.History.AttachLabel (AttachLabelResponse (..))
import Domain.Label (LabelName, labelNameText)
import Domain.Shared.Id (Id, Kind (KTx))
import Domain.Shared.IdResolution (displayIdAmong)
import Interface.Catalog.Cli.History
import Interface.Catalog.Language (Language)
import Interface.Presenter.History.Log (joinTexts)


presentAttached :: Language -> AttachLabelResponse -> [Text]
presentAttached lang response =
    [historyText lang (LabelAttached (responseLabel response) (responseLabelledTx response))]


-- | @known@ は帳簿の全 Tx（短縮 ID を帳簿内で一意にするため）。
presentLabels :: Language -> [Id 'KTx] -> [(LabelName, [Id 'KTx])] -> [Text]
presentLabels lang known = \case
    [] -> [historyText lang LabelNone]
    labels -> concatMap row labels
    where
        row (name, txs) =
            historyText lang (LabelEntry (labelNameText name) (joinTexts lang (map (displayIdAmong known) txs)))
                : [historyText lang (LabelAmbiguous (labelNameText name)) | length txs > 1]
