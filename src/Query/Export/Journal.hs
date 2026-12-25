-- | 仕訳明細の出力（FR-EXP-002）
module Query.Export.Journal
    ( journalColumns
    , journalExport
    , journalRows
    )
where

import Domain.Book (BookState)
import Query.Export.Document
import Query.Export.Journal.Column
import Query.Export.Journal.Row
import Query.Export.Value


journalExport :: ExportFormat -> ExportScope -> BookState -> Either ExportError ExportDocument
journalExport format scope state = case format of
    ExportText -> Left (UnsupportedExportFormat ExportText)
    _ -> do
        rows <- journalRows scope state
        let
            omissions = case format of
                ExportCsv -> [OmissionDecisionRationale, OmissionRelations, OmissionEvidenceOriginals]
                _ -> [OmissionRelations, OmissionEvidenceOriginals]
        pure
            ExportDocument {
                documentKind = "journal"
                , documentFormat = format
                , documentTable = case format of
                    ExportCsv -> Just (tableOf journalColumns rows)
                    _ -> Nothing
                , documentJson = case format of
                    ExportJson -> Just (envelope "journal" scope omissions [("rows", ValueList rows)])
                    _ -> Nothing
                , documentText = Nothing
                , documentRows = Just (length rows)
                , documentOmissions = omissions
                }
