-- | 報告書のテキスト形式（設計書 10.4）。
module Query.Export.Report.TextForm
    ( reportText
    )
where

import Data.Text (Text)

import Data.Text qualified as T

import Domain.Reporting
    ( FinalizedReport
    , ReportRange (..)
    , ReportSpec (..)
    , finalizedEdition
    , finalizedId
    , finalizedSpec
    , finalizedStatement
    , reportTitle
    , statementLimitations
    , statementPolicies
    , statementStatus
    )
import Domain.Shared.DateRange (rangeEnd, rangeStart)
import Domain.Shared.Id (displayPolicyRef)
import Query.Export.Document
import Query.Export.Report.Word
import Query.Export.Value


-- | テキスト形式：ヘッダ（範囲・状態・方針・制約）と表示行（設計書 10.4）。
reportText :: [FinalizedReport] -> [ExportValue] -> Text
reportText reports values =
    T.unlines (concat (zipWith one reports values))
    where
        one report value =
            [ "report: " <> idText (finalizedId report)
            , "title: " <> oneLine (reportTitle (finalizedEdition report))
            , "kind: " <> reportKindCode (reportKind (finalizedSpec report))
            , "status: " <> reportStatusCode (statementStatus (finalizedStatement report))
            , "range: " <> rangeText (reportRange (finalizedSpec report))
            , ( "policies: "
                    <> T.intercalate
                        ", "
                        (map displayPolicyRef (statementPolicies (finalizedStatement report)))
              )
            , "limitations:"
            ]
                <> map
                    (("  - " <>) . oneLine)
                    (statementLimitations (finalizedStatement report))
                <> map figureLine (figuresOf value)
                <> [""]
        figuresOf = \case
            ValueObject pairs -> case lookup "figures" pairs of
                Just (ValueList figures) -> figures
                _ -> []
            _ -> []
        figureLine figure =
            T.replicate (2 * depthOf figure) " "
                <> oneLine (fieldText "label" figure)
                <> " "
                <> fieldText "amount_minor" figure
                <> " "
                <> fieldText "currency" figure
                <> " (debit "
                <> fieldText "debit_minor" figure
                <> ", credit "
                <> fieldText "credit_minor" figure
                <> ")"
        depthOf figure = case fieldOf "depth" figure of
            Just (ValueInteger depth) -> fromIntegral depth
            _ -> 0
        fieldOf key = \case
            ValueObject pairs -> lookup key pairs
            _ -> Nothing
        fieldText key figure = case fieldOf key figure of
            Just (ValueText value) -> value
            _ -> ""
        rangeText = \case
            AsOfDay day -> dayText day
            During range -> dayText (rangeStart range) <> ".." <> dayText (rangeEnd range)
        oneLine = T.unwords . T.words
