-- | プレゼンター：財務諸表の行の名前。科目の行は記録した名前のまま、導いた行は画面の言語で示す。
module Interface.Presenter.Reporting.Figure (figureName) where

import Data.Text (Text)

import Domain.Reporting (derivedLineOf)
import Interface.Catalog.Language (Language)
import Interface.Catalog.Reporting.Figure (derivedLineText)


-- | 行の鍵と、記録した名前から。
figureName :: Language -> Text -> Text -> Text
figureName lang key label = maybe label (derivedLineText lang) (derivedLineOf key)
