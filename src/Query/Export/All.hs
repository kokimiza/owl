-- | 帳簿全体の出力（FR-EXP-001）
module Query.Export.All
    ( allExport
    )
where

import Data.List (sortOn)

import Domain.Book
    ( BookState
    , bookChart
    , bookCounterparties
    , bookEvidence
    , bookOffices
    , bookReports
    )
import Domain.Book.Account (code, findAllAccounts)
import Domain.Evidence (findAllEvidence)
import Domain.Master.Counterparty (findAllCounterparties)
import Domain.Master.Office (findAllOffices)
import Domain.Reporting (allReports)
import Query.Export.Aggregate
import Query.Export.Document
import Query.Export.Journal
import Query.Export.Master
import Query.Export.Report
import Query.Export.Trace
import Query.Export.Value
import Query.Traceability (TraceProjection, projectionBreakdowns)


-- 帳簿全体（FR-EXP-001） -----------------------------------------------------

allExport :: ExportScope -> BookState -> TraceProjection -> Either ExportError ExportDocument
allExport scope state projection = do
    journal <- journalRows scope state
    let
        reports =
            map
                (reportValue (projectionBreakdowns projection) scope state)
                (filter (reportInRange scope) (allReports (bookReports state)))
        (nodes, edges) = traceValues scope Nothing projection
        (aggregates, withheld) = aggregateExport state
        omissions = OmissionEvidenceOriginals : withheld
    pure
        ExportDocument {
            documentKind = "all"
            , documentFormat = ExportJson
            , documentTable = Nothing
            , documentJson =
                Just
                    ( envelope
                        "all"
                        scope
                        omissions
                        ( [ ("book", bookValue state)
                          , ("journal", ValueList journal)
                          , ("accounts", ValueList (map accountValue accounts))
                          , ("counterparties", ValueList (map counterpartyValue counterparties))
                          , ("offices", ValueList (map officeValue offices))
                          , ("reports", ValueList reports)
                          , ("evidence", ValueList (map evidenceValue evidence))
                          ,
                              ( "trace"
                              , ValueObject
                                    [("nodes", ValueList nodes), ("edges", ValueList edges)]
                              )
                          ]
                            <> [("aggregates", ValueObject aggregates)]
                        )
                    )
            , documentText = Nothing
            , documentRows = Nothing
            , documentOmissions = omissions
            }
    where
        accounts = sortOn code (findAllAccounts (bookChart state))
        counterparties = findAllCounterparties (bookCounterparties state)
        offices = findAllOffices (bookOffices state)
        evidence = findAllEvidence (bookEvidence state)
