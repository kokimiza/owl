-- | 証憑・取込・保存先の、型と欄の扱い。
module Query.Export.Classification.Evidence
    ( evidenceFields
    )
where

import Query.Export.Classification.Field


evidenceFields :: [TypeFields]
evidenceFields =
    [ shown
        "Domain.Evidence.Document.AcquisitionMethod"
        [ "EInvoice"
        , "ElectronicTransaction"
        , "EmailAttachment"
        , "EmailBody"
        , "ExternalSystemImport"
        , "ManualImport"
        , "OtherAcquisition"
        , "PaperOriginal"
        , "ScannedPaper"
        , "WebDownload"
        ]
    , shown
        "Domain.Evidence.Document.DocumentKind"
        [ "BankStatement"
        , "CardStatement"
        , "Contract"
        , "CreditNote"
        , "DebitNote"
        , "DeliveryNote"
        , "Invoice"
        , "OtherBusinessDocument"
        , "PaymentNotice"
        , "PurchaseOrder"
        , "Receipt"
        ]
    , shown
        "Domain.Evidence.Record.SearchItem"
        ["AmountSearch", "CounterpartySearch", "TransactionDateSearch"]
    , shown "Domain.Ingestion.Profile.AmountColumns" ["InOut", "Signed"]
    , shown "Domain.Ingestion.Profile.AmountFormat" ["AmountFormat"]
    , shown "Domain.Ingestion.Profile.Column" ["Named", "Numbered"]
    , shown "Domain.Ingestion.Batch.Coverage" ["DeclaredCoverage", "InferredCoverage"]
    , shown "Domain.Ingestion.Profile.DateFormat" ["YmdHyphen", "YmdSlash"]
    , shown
        "Domain.Ingestion.Observation.DuplicateBasis"
        [ "FingerprintMatch"
        , "UserConfirmedDuplicate"
        ]
    , shown "Domain.Ingestion.Profile.Encoding" ["Cp932", "Utf8"]
    , shown "Domain.Ingestion.Batch.ImportBatch" ["ImportBatch"]
    , shown "Domain.Ingestion.Batch.ImportResult" ["ImportResult"]
    , shown
        "Domain.Ingestion.State.IngestionState"
        ["batches", "observations", "profiles", "recordedRows", "reopenedRows", "sameMovements"]
    , shown "Domain.Ingestion.Profile.NegativeFormat" ["Minus", "Parentheses", "Triangle"]
    , shown
        "Domain.Ingestion.Row.NormalizedRow"
        [ "rowAmount"
        , "rowBalance"
        , "rowCounterparty"
        , "rowDate"
        , "rowDescription"
        , "rowReference"
        ]
    , shown
        "Domain.Ingestion.Observation.Observation"
        [ "duplicateCandidate"
        , "normalizedRow"
        , "observedId"
        , "rawCells"
        , "rejectedFacts"
        , "resolution"
        , "rowFingerprint"
        , "sourceBatch"
        , "sourceRow"
        ]
    , shown
        "Domain.Ingestion.Profile.ProfileInput"
        [ "profileAmount"
        , "profileAmountFormat"
        , "profileBalance"
        , "profileCounterparty"
        , "profileDate"
        , "profileDelimiter"
        , "profileDescription"
        , "profileEncoding"
        , "profileHeaderRows"
        , "profileReference"
        ]
    , shown "Domain.Ingestion.Profile.ProfileRef" ["ProfileRef"]
    , shown
        "Domain.Ingestion.Observation.Resolution"
        [ "Duplicate"
        , "Identified"
        , "Ignored"
        , "Unresolved"
        ]
    , shown "Domain.Ingestion.Row.RowError" ["rowErrorCells", "rowErrorIssues", "rowErrorNumber"]
    , shown
        "Domain.Ingestion.Row.RowIssue"
        [ "AmbiguousColumn"
        , "InvalidInOut"
        , "MissingColumn"
        , "issueCell"
        ]
    , shown "Domain.Label.LabelName" ["LabelName"]
    , shown "Domain.Label.LabelState" ["LabelState"]
    , shown "Domain.Redaction.RedactionState" ["originalsRedacted", "valuesRedacted"]
    , shown
        "Domain.Storage.Location.Availability"
        [ "Claimed"
        , "Corrupted"
        , "Missing"
        , "Offline"
        , "Online"
        , "Unknown"
        , "Unreachable"
        , "Verified"
        ]
    ]
