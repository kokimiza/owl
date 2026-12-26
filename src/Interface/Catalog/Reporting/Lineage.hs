{-# LANGUAGE TemplateHaskell #-}

{- | 文言：報告版の系譜（FR-RPT-026、設計書 6.17.8）。
文言の正本は @messages/reporting/lineage/@ の JSON 定義。
-}
module Interface.Catalog.Reporting.Lineage
    ( LineageText (..)
    , lineageText
    )
where

import Data.Text (Text)
import Haraglide.TH (defaultSettings, haraglideDispatcher, settingsBaseLocale, settingsDirectory)

import Interface.Catalog.Language (Language, localeOf)


$( haraglideDispatcher
    defaultSettings {
        settingsDirectory = "messages/reporting/lineage"
        , settingsBaseLocale = "en"
        }
    ["en", "ja"]
 )


-- | 引数は、文の中に出る順
data LineageText
    = -- | 報告版・表題
      ReportLine Text Text
    | OriginalRelation
    | -- | 報告版・理由
      ReplacesRelation Text Text
    | RestatesRelation Text
    | -- | 報告版・方針
      RetrospectiveRelation Text Text
    | -- | 報告版・理由
      ReclassifiesRelation Text Text
    | AncestorsLine Text
    | -- | 判断・理由
      DecisionLine Text Text
    | ApprovedLine Text
    | NotApprovedLine
    | -- | 日付・方法・宛先
      IssuedLine Text Text Text
    | ReferenceLine Text
    | NoteLine Text
    | NotIssuedLine
    | PublicationWord
    | SubmissionWord
    | DeliveryWord
    | LinesHeading
    | CodeColumn
    | NameColumn
    | ReportedColumn
    | EntriesColumn
    | EffectColumn
    | AmountColumn
    | NoValue
    | EffectsHeading
    | DecisionColumn
    | PolicyRoutineWord
    | OmittedLines Int
    | ContributionsLostLine
    deriving stock (Eq, Show)


lineageText :: Language -> LineageText -> Text
lineageText lang = \case
    ReportLine a b -> reportLine locale a b
    OriginalRelation -> original locale
    ReplacesRelation a b -> replaces locale b a
    RestatesRelation a -> restates locale a
    RetrospectiveRelation a b -> retrospective locale b a
    ReclassifiesRelation a b -> reclassifies locale b a
    AncestorsLine a -> ancestors locale a
    DecisionLine a b -> decisionLine locale a b
    ApprovedLine a -> approved locale a
    NotApprovedLine -> notApproved locale
    IssuedLine a b c -> issued locale b a c
    ReferenceLine a -> issueReference locale a
    NoteLine a -> issueNote locale a
    NotIssuedLine -> notIssued locale
    PublicationWord -> publication locale
    SubmissionWord -> submission locale
    DeliveryWord -> delivery locale
    LinesHeading -> linesHeading locale
    CodeColumn -> codeColumn locale
    NameColumn -> nameColumn locale
    ReportedColumn -> reportedColumn locale
    EntriesColumn -> entriesColumn locale
    EffectColumn -> effectColumn locale
    AmountColumn -> amountColumn locale
    NoValue -> noValue locale
    EffectsHeading -> effectsHeading locale
    DecisionColumn -> decisionColumn locale
    PolicyRoutineWord -> policyRoutine locale
    OmittedLines n -> omitted locale n
    ContributionsLostLine -> contributionsLost locale
    where
        locale = localeOf lang
