{-# LANGUAGE TemplateHaskell #-}

-- | 文言：索引・書き出しと、法定保存の判定（設計書 6.20）（正本は @messages/cli/originals/export/@）。
module Interface.Catalog.Cli.Originals.Export
    ( unlinkedCounterpartyText
    , confirmOriginalsText
    , cancelledExportText
    , checkDiskText
    , badReferenceText
    , noDecisionText
    , practiceLabelText
    , priorDecisionText
    , pastObservationText
    , staleIndexText
    , noIndexText
    , orphanLabelText
    , rowsLabelText
    , noBookText
    , unknownFieldText
    , checkResultText
    , missingSourceText
    , indexCreatedText
    , currentIndexText
    , alreadyAddedText
    , verifiedRowsText
    , arrangementText
    , complianceText
    , errInvalidPeriodText
    , errOutputMismatchText
    )
where

import Data.Text (Text)
import Haraglide.TH (defaultSettings, haraglideDispatcher, settingsBaseLocale, settingsDirectory)

import Domain.Preservation.Compliance (ComplianceResult (..))
import Domain.Preservation.Practice (SearchArrangement (..))
import Interface.Catalog.Language (Language, localeOf)


$( haraglideDispatcher
    defaultSettings {settingsDirectory = "messages/cli/originals/export", settingsBaseLocale = "en"}
    ["en", "ja"]
 )


-- | 記載の取引先がマスタになく、結べなかったこと（証憑の表示用 ID を渡す）。
unlinkedCounterpartyText :: Language -> Text -> Text
unlinkedCounterpartyText lang = unlinkedCounterparty (localeOf lang)


confirmOriginalsText :: Language -> Text
confirmOriginalsText lang = confirmOriginals (localeOf lang)


cancelledExportText :: Language -> Text
cancelledExportText lang = cancelledExport (localeOf lang)


checkDiskText :: Language -> Text
checkDiskText lang = checkDisk (localeOf lang)


badReferenceText :: Language -> Text
badReferenceText lang = badReference (localeOf lang)


noDecisionText :: Language -> Text
noDecisionText lang = noDecision (localeOf lang)


practiceLabelText :: Language -> Text
practiceLabelText lang = practiceLabel (localeOf lang)


priorDecisionText :: Language -> Text
priorDecisionText lang = priorDecision (localeOf lang)


pastObservationText :: Language -> Text
pastObservationText lang = pastObservation (localeOf lang)


staleIndexText :: Language -> Text
staleIndexText lang = staleIndex (localeOf lang)


noIndexText :: Language -> Text
noIndexText lang = noIndex (localeOf lang)


orphanLabelText :: Language -> Text
orphanLabelText lang = orphanLabel (localeOf lang)


rowsLabelText :: Language -> Text
rowsLabelText lang = rowsLabel (localeOf lang)


noBookText :: Language -> Text
noBookText lang = noBook (localeOf lang)


unknownFieldText :: Language -> Text
unknownFieldText lang = unknownField (localeOf lang)


checkResultText :: Language -> Text
checkResultText lang = checkResult (localeOf lang)


missingSourceText :: Language -> Text
missingSourceText lang = missingSource (localeOf lang)


indexCreatedText :: Language -> Text
indexCreatedText lang = indexCreated (localeOf lang)


currentIndexText :: Language -> Text
currentIndexText lang = currentIndex (localeOf lang)


alreadyAddedText :: Language -> Text
alreadyAddedText lang = alreadyAdded (localeOf lang)


verifiedRowsText :: Language -> Text
verifiedRowsText lang = verifiedRows (localeOf lang)


arrangementText :: Language -> SearchArrangement -> Text
arrangementText lang = \case
    SearchFunction -> arrangementSearch loc
    SalesThresholdExemption -> arrangementSales loc
    OrganizedPaperOutput -> arrangementPaper loc
    GraceMeasure -> arrangementGrace loc
    OtherException detail -> arrangementOther loc detail
    where
        loc = localeOf lang


complianceText :: Language -> ComplianceResult -> Text
complianceText lang = \case
    Compliant -> complianceCompliant loc
    PartiallyCompliant -> compliancePartial loc
    NonCompliant -> complianceNon loc
    NotApplicable -> complianceNA loc
    NeedsReview -> complianceReview loc
    NotEvaluated -> complianceNotEvaluated loc
    where
        loc = localeOf lang


errInvalidPeriodText :: Language -> Text
errInvalidPeriodText lang = errInvalidPeriod (localeOf lang)


errOutputMismatchText :: Language -> Text
errOutputMismatchText lang = errOutputMismatch (localeOf lang)
