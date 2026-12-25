{-# LANGUAGE TemplateHaskell #-}

-- | 文言：会計判断と報告の種類（正本は @messages/traceability/explain/decision/@）。
module Interface.Catalog.Traceability.Explain.Decision
    ( decisionKindText
    , treatmentText
    , decisionStatusText
    , reportKindText
    , reportBasisText
    )
where

import Data.Text (Text)
import Haraglide.TH (defaultSettings, haraglideDispatcher, settingsBaseLocale, settingsDirectory)

import Domain.Decision (DecisionKind (..), DecisionStatus (..))
import Domain.Policy (Treatment (..))
import Domain.Reporting.Statement (ReportBasis (..), ReportKind (..))
import Interface.Catalog.Language (Language, localeOf)


$( haraglideDispatcher
    defaultSettings {
        settingsDirectory = "messages/traceability/explain/decision"
        , settingsBaseLocale = "en"
        }
    ["en", "ja"]
 )


decisionKindText :: Language -> DecisionKind -> Text
decisionKindText lang = \case
    Recognition -> decisionRecognition loc
    NonRecognition -> decisionNonRecognition loc
    Measurement -> decisionMeasurement loc
    Classification -> decisionClassification loc
    Estimate -> decisionEstimate loc
    Settlement -> decisionSettlement loc
    where
        loc = localeOf lang


treatmentText :: Language -> Treatment -> Text
treatmentText lang = \case
    Expense -> treatmentExpense loc
    CapitalizePPE -> treatmentCapitalize loc
    RecognizePayable -> treatmentPayable loc
    RecognizeReceivable -> treatmentReceivable loc
    RecognizeRevenue -> treatmentRevenue loc
    SettleOpenItem -> treatmentSettle loc
    TransferFunds -> treatmentTransfer loc
    OwnerEquity -> treatmentOwnerEquity loc
    Borrow -> treatmentBorrow loc
    Repay -> treatmentRepay loc
    NoEntry -> treatmentNoEntry loc
    Depreciate -> treatmentDepreciate loc
    Dispose -> treatmentDispose loc
    OtherTreatment detail -> treatmentOther loc detail
    where
        loc = localeOf lang


decisionStatusText :: Language -> DecisionStatus -> Text
decisionStatusText lang = \case
    Proposed -> decisionProposed loc
    Confirmed -> decisionConfirmed loc
    Superseded _ _ -> decisionSuperseded loc
    Withdrawn _ -> decisionWithdrawn loc
    where
        loc = localeOf lang


reportKindText :: Language -> ReportKind -> Text
reportKindText lang = \case
    TrialBalance -> reportTrial loc
    BalanceSheet -> reportBalanceSheet loc
    IncomeStatement -> reportIncome loc
    where
        loc = localeOf lang


reportBasisText :: Language -> ReportBasis -> Text
reportBasisText lang = \case
    PostedOnly -> basisPosted loc
    IncludingDrafts -> basisDrafts loc
    where
        loc = localeOf lang
