-- | 確定報告の出力（FR-EXP-003）
module Query.Export.Report
    ( reportColumns
    , reportExport
    , selectedReports
    , reportInRange
    , reportKindCode
    , reportKindLabel
    , reportStatusLabel
    , reportStatusCode
    , reportValue
    , flattenFigure
    , reportText
    )
where

import Domain.Book (BookState, bookReports)
import Domain.Reporting
    ( FinalizedReport
    , ReportId
    , ReportRange (..)
    , ReportSpec (..)
    , allReports
    , finalizedSpec
    , findReport
    )
import Domain.Shared.DateRange (rangeEnd, rangeStart)
import Query.Export.Document
import Query.Export.Report.Column
import Query.Export.Report.TextForm
import Query.Export.Report.Value
import Query.Export.Report.Word
import Query.Export.Value
import Query.ReportBreakdowns (ReportBreakdowns)


reportExport
    :: ReportBreakdowns
    -> ExportFormat
    -> ExportScope
    -> Maybe ReportId
    -> BookState
    -> Either ExportError ExportDocument
reportExport breakdowns format scope specified state = do
    reports <- selectedReports scope specified state
    let
        values = map (reportValue breakdowns scope state) reports
        rows = concatMap figureRowsOf values
        omissions = case format of
            ExportJson -> []
            _ -> [OmissionFigureContributions]
    pure
        ExportDocument {
            documentKind = "report"
            , documentFormat = format
            , documentTable = case format of
                ExportCsv -> Just (tableOf reportColumns rows)
                _ -> Nothing
            , documentJson = case format of
                ExportJson ->
                    Just (envelope "report" scope omissions [("reports", ValueList values)])
                _ -> Nothing
            , documentText = case format of
                ExportText -> Just (reportText reports values)
                _ -> Nothing
            , documentRows = Just (length rows)
            , documentOmissions = omissions
            }
    where
        figureRowsOf = \case
            ValueObject pairs -> case lookup "figures" pairs of
                Just (ValueList figures) -> figures
                _ -> []
            _ -> []


selectedReports
    :: ExportScope -> Maybe ReportId -> BookState -> Either ExportError [FinalizedReport]
selectedReports scope specified state = case specified of
    Just reportId -> case findReport reportId (bookReports state) of
        Nothing -> Left (UnknownExportReport reportId)
        Just report
            | reportInRange scope report -> Right [report]
            | otherwise -> Left (ReportNotInScope reportId)
    Nothing ->
        case filter (reportInRange scope) (allReports (bookReports state)) of
            [] -> Left NoFinalizedReport
            reports -> Right reports


reportInRange :: ExportScope -> FinalizedReport -> Bool
reportInRange scope report = case reportRange (finalizedSpec report) of
    AsOfDay day -> inRange scope day
    During range ->
        all (<= rangeEnd range) (scopeFrom scope)
            && all (rangeStart range <=) (scopeTo scope)
