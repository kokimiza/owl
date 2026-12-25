-- | 記録の要約・関係・不足・由来の行（設計書 11.3）。
module Interface.Presenter.Traceability.Explain.Line
    ( labelled
    , labelAmount
    , summaryLine
    , edgeLine
    , provenanceLines
    , gapLines
    )
where

import Data.Text (Text)

import Data.Text qualified as T

import Domain.Shared.Id (displayId)
import Domain.Shared.Money (Money (..))
import Domain.Shared.Reason (reasonToText)
import Interface.Catalog.Journal.JournalList (moneyText)
import Interface.Catalog.Language (Language)
import Interface.Catalog.Traceability.Explain
import Interface.Presenter.Traceability.Explain.Word
import Query.Traceability


-- 部品 -----------------------------------------------------------------------

labelled :: Text -> Text -> Text
labelled label value = T.unwords [label, value]


labelAmount :: Language -> Money -> Text
labelAmount lang money = T.unwords [amountLabelText lang, moneyText lang money]


summaryLine :: Language -> (NodeRef -> Text) -> NodeSummary -> Text
summaryLine lang display summary =
    T.unwords $
        [ display (summaryRef summary)
        , kindWord lang (summaryKind summary)
        , labelText lang (summaryLabel summary)
        , statusWord lang (summaryStatus summary)
        ]
            <> [moneyText lang amount | Just amount <- [summaryAmount summary]]
            <> [T.show day | Just day <- [summaryDate summary]]
            <> [ T.unwords [recordedInLabelText lang, displayId (txRefId tx)]
               | Just tx <- [summaryRecordedIn summary]
               ]
            <> map (gapWord lang display) (summaryGaps summary)


edgeLine :: Language -> (NodeRef -> Text) -> Edge -> Text
edgeLine lang display edge =
    T.unwords $
        [ relationWord lang (edgeRelation edge)
        , display (edgeFrom edge)
        , arrowText lang
        , display (edgeTo edge)
        ]
            <> [moneyText lang amount | Just amount <- [edgeAmount edge]]
            <> [T.unwords [dateLabelText lang, T.show day] | Just day <- [edgeEffectiveOn edge]]
            <> [T.unwords [reasonLabelText lang, reasonToText reason] | Just reason <- [edgeReason edge]]
            <> [ T.unwords [recordedInLabelText lang, displayId (txRefId tx)]
               | Just tx <- [edgeRecordedIn edge]
               ]
            <> [ T.unwords [endedInLabelText lang, displayId (txRefId tx)]
               | Just tx <- [edgeEndedIn edge]
               ]
            <> [ T.unwords [reasonLabelText lang, reasonToText reason]
               | Just reason <- [edgeEndedReason edge]
               , not (edgeActive edge)
               ]


provenanceLines :: Language -> (NodeRef -> Text) -> Provenance -> [Text]
provenanceLines lang display result =
    [provenanceHeadingText lang]
        <> [ indentText lang <> branchText lang <> display ref
           | ref <- provenancePath result
           ]
        <> gapLines lang display (provenanceGaps result)


gapLines :: Language -> (NodeRef -> Text) -> [Gap] -> [Text]
gapLines lang display gaps =
    gapsHeadingText lang
        : if null gaps
            then [indentText lang <> noGapsText lang]
            else [indentText lang <> branchText lang <> gapWord lang display gap | gap <- gaps]
