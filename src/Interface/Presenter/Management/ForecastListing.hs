{- | プレゼンター：資金繰り予測（@owl forecast@、設計書 6.24.7）。

残高の予測には、基準の推計・加えた予定・数えられなかったもの・計算の条件を必ず添える。
-}
module Interface.Presenter.Management.ForecastListing
    ( presentForecastBalances
    , presentForecastValidity
    , presentForecastSettlement
    )
where

import Data.Text (Text)

import Data.Text qualified as T

import Interface.Catalog.Journal.JournalList (groupDigits)
import Interface.Catalog.Language (Language)
import Interface.Catalog.Management.Budget (ManagementText (..), managementText)
import Interface.Presenter.Management.Budget.ForecastNote
import Interface.Presenter.Table (renderTable)
import Query.ManagementView


-- | 週ごとの残高。確率的な予測を出せないときは、期日ベースの推計だけの表にする。
presentForecastBalances :: Language -> ForecastReport -> [Text]
presentForecastBalances lang report =
    [contextLine lang report]
        <> table
        <> collectionNotes lang report
        <> plannedNotes lang report
        <> basisNotes lang report
        <> shortfallNotes lang report
        <> warningNotes lang report
        <> [managementText lang ForecastIntervalDefinition | frProbabilistic report]
        <> [conditionLine lang report]
    where
        table
            | frProbabilistic report =
                renderTable
                    (map (managementText lang) (ForecastColumnDate : bandColumns <> [ForecastColumnBaseline]))
                    [ T.show (fbrDate band) : map groupDigits ([fbrMedian band, fbrLower band, fbrUpper band] <> [due])
                    | (band, (_, due)) <- zip (frBands report) (frBaseline report)
                    ]
            | otherwise =
                renderTable
                    (map (managementText lang) [ForecastColumnDate, ForecastColumnBaseline])
                    [[T.show day, groupDigits due] | (day, due) <- frBaseline report]
        bandColumns = [ForecastColumnMedian, ForecastColumnLower, ForecastColumnUpper]


-- | モデルごとの、学習に使った記録・過去の時点での検証・前提。
presentForecastValidity :: Language -> ForecastReport -> [Text]
presentForecastValidity lang report =
    contextLine lang report
        : concatMap (modelNotes lang) (frModels report) <> [conditionLine lang report]


-- | 取引先ごとの回収の傾向。
presentForecastSettlement :: Language -> ForecastReport -> [Text]
presentForecastSettlement lang report =
    contextLine lang report
        : if null (frCounterpartyEffects report)
            then [managementText lang ForecastCounterpartyNone]
            else
                counterpartyNotes lang report
                    <> [managementText lang ForecastWarnHierarchicalReference]


contextLine :: Language -> ForecastReport -> Text
contextLine lang report =
    managementText lang $
        ForecastContext
            (T.show (frOrigin report))
            (frHorizonWeeks report)
            (groupDigits (frOpeningCash report))


conditionLine :: Language -> ForecastReport -> Text
conditionLine lang report =
    managementText
        lang
        (ForecastConditionLine (groupDigits (toInteger (frRuns report))) (T.show (frSeed report)))
