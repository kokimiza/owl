{-# LANGUAGE TemplateHaskell #-}

{- | 文言：帳簿の状態（@owl status@）。
文言の正本は @messages/cli/status/@ の JSON 定義。
-}
module Interface.Catalog.Cli.Status
    ( StatusText (..)
    , statusText
    , nextActionText
    )
where

import Data.Text (Text)
import Haraglide.TH (defaultSettings, haraglideDispatcher, settingsBaseLocale, settingsDirectory)

import Interface.Catalog.Language (Language, localeOf)
import Query.StatusView (NextAction (..))


$( haraglideDispatcher
    defaultSettings {
        settingsDirectory = "messages/cli/status"
        , settingsBaseLocale = "en"
        }
    ["en", "ja"]
 )


data StatusText
    = NoBook
    | BookLine Text
    | Unnamed
    | PeriodOpen Text
    | PeriodClosed Text
    | PeriodNone
    | CurrencyLine
    | ObservationsHeading
    | Imported Int
    | Unresolved Int
    | AccountingHeading
    | Proposed Int
    | Drafts Int
    | EvidenceHeading
    | Missing Int
    | Overdue Int
    | PreservationHeading
    | Electronic Int
    | PreservationOpen Int
    | DraftRules Int
    | IntegrityHeading
    | Tips Int
    | Diverged
    | Single
    | Problems Int
    | Sound
    | Warnings Int
    | CheckIntegrity
    | NextHeading
    | NothingToDo
    | CreateYear
    | -- | 集計した日
      OpenItemsHeading Text
    | -- | 集計した日より後の、転記済みの仕訳の数
      LaterEntries Int
    | Payables Text
    | Receivables Text
    | ReconciliationHeading
    | ReconciliationNone
    | ReconciledAccount Text Text
    | StatementAmount Text
    | StatementUnknown
    | LedgerAmount Text
    | DifferenceAmount Text
    | ClosingHeading
    | ClosingReady
    | ClosingNeedsAck Int
    | ClosingNotReady Int
    | PeersConnected Int Int
    | PeersStopped Int
    | UnknownPeriod Text
    deriving stock (Eq, Show)


statusText :: Language -> StatusText -> Text
statusText lang = \case
    NoBook -> noBook locale
    BookLine name -> book locale name
    Unnamed -> unnamed locale
    PeriodOpen p -> periodOpen locale p
    PeriodClosed p -> periodClosed locale p
    PeriodNone -> periodNone locale
    CurrencyLine -> currency locale
    ObservationsHeading -> observations locale
    Imported n -> imported locale n
    Unresolved n -> unresolved locale n
    AccountingHeading -> accounting locale
    Proposed n -> proposed locale n
    Drafts n -> drafts locale n
    EvidenceHeading -> evidence locale
    Missing n -> missing locale n
    Overdue n -> overdue locale n
    PreservationHeading -> preservation locale
    Electronic n -> electronic locale n
    PreservationOpen n -> preservationOpen locale n
    DraftRules n -> draftRules locale n
    IntegrityHeading -> integrity locale
    Tips n -> tips locale n
    Diverged -> diverged locale
    Single -> single locale
    Problems n -> problems locale n
    Sound -> sound locale
    Warnings n -> warnings locale n
    CheckIntegrity -> checkIntegrity locale
    NextHeading -> next locale
    NothingToDo -> nothing locale
    CreateYear -> createYear locale
    OpenItemsHeading day -> openItemsHeading locale day
    LaterEntries n -> laterEntries locale n
    Payables amount' -> payables locale amount'
    Receivables amount' -> receivables locale amount'
    ReconciliationHeading -> reconciliationHeading locale
    ReconciliationNone -> reconciliationNone locale
    ReconciledAccount account' day' -> reconciledAccount locale account' day'
    StatementAmount amount' -> statementAmount locale amount'
    StatementUnknown -> statementUnknown locale
    LedgerAmount amount' -> ledgerAmount locale amount'
    DifferenceAmount amount' -> differenceAmount locale amount'
    ClosingHeading -> closingHeading locale
    ClosingReady -> closingReady locale
    ClosingNeedsAck count' -> closingNeedsAck locale count'
    ClosingNotReady count' -> closingNotReady locale count'
    PeersConnected connected' known' -> peersConnected locale connected' known'
    PeersStopped known' -> peersStopped locale known'
    UnknownPeriod period' -> unknownPeriod locale period'
    where
        locale = localeOf lang


nextActionText :: Language -> NextAction -> Text
nextActionText lang = \case
    ResolveObservations -> resolveObservations locale
    ConfirmDecisions -> confirmDecisions locale
    PostDrafts -> postDrafts locale
    AttachEvidence -> attachEvidence locale
    SettleOverdue -> settleOverdue locale
    ReviewPreservation -> reviewPreservation locale
    ReviewDraftRules -> reviewDraftRules locale
    where
        locale = localeOf lang
