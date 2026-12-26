{- | プレゼンター：報告版の系譜（FR-RPT-026、設計書 6.17.8）。
元の版との関係・根拠の判断・承認と交付の経緯に続けて、各表示行が何からできているかを示す。
-}
module Interface.Presenter.Reporting.Lineage
    ( presentReportLineage
    )
where

import Data.Foldable (toList)
import Data.List (partition)
import Data.Maybe (isNothing)
import Data.Text (Text)

import Data.Text qualified as T

import Application.Port.Resolve.Reference (displayDecisionIn, displayReportIn)
import Domain.Book (BookState, bookDecisions, bookReports)
import Domain.Decision (DecisionReason (..), decisionReason, findDecision)
import Domain.Reporting
import Domain.Shared.Id (displayPolicyRef)
import Domain.Shared.Money (Money, minor)
import Domain.Shared.Reason (reasonToText)
import Interface.Catalog.Journal.JournalList (groupDigits)
import Interface.Catalog.Language (Language)
import Interface.Catalog.Reporting.Lineage
import Interface.Presenter.Reporting.Figure (figureName)
import Interface.Presenter.Table (renderTable)
import Query.ReportLineageView


presentReportLineage :: Language -> BookState -> ReportLineageView -> [Text]
presentReportLineage lang state view =
    say (ReportLine (shown (lineageReport view)) title)
        : say (relation (lineageRelation view))
        : [ say (AncestorsLine (T.unwords (map shown earlier)))
          | let
                earlier = lineageAncestors view
          , length earlier > 1
          ]
            <> [ say
                    ( DecisionLine
                        (decision d)
                        (foldMap (because . decisionReason) (findDecision d (bookDecisions state)))
                    )
               | d <- lineageDecisions view
               ]
            <> [say (maybe NotApprovedLine (ApprovedLine . T.show) (lineageApprovedOn view))]
            <> ( if null (lineageIssuances view)
                    then [say NotIssuedLine]
                    else concatMap issued (lineageIssuances view)
               )
            <> [say LinesHeading]
            <> renderTable
                (map say [CodeColumn, NameColumn, ReportedColumn, EntriesColumn, EffectColumn, AmountColumn])
                [ [ compositionKey c
                  , named c
                  , maybe (say NoValue) yen (compositionAsReported c)
                  , maybe (say NoValue) total (compositionContributions c)
                  , if null (compositionEffects c) then say NoValue else total (compositionEffects c)
                  , yen (compositionAmount c)
                  ]
                | c <- used
                ]
            <> [say ContributionsLostLine | any (isNothing . compositionContributions) (lineageLines view)]
            <> [say (OmittedLines (length unused)) | not (null unused)]
            <> effects [(decision d, c, amount) | c <- lineageLines view, (d, amount) <- compositionEffects c]
    where
        say = lineageText lang
        named c = figureName lang (compositionKey c) (compositionLabel c)
        (used, unused) = partition hasAmount (lineageLines view)
        -- 打ち消し合って 0 になった行は、寄与か影響額があるので残る
        hasAmount c =
            any ((/= 0) . minor) (compositionAmount c : toList (compositionAsReported c))
                || not (null (concat (compositionContributions c)) && null (compositionEffects c))
        shown = displayReportIn (bookReports state)
        decision = displayDecisionIn (bookDecisions state)
        title = foldMap (reportTitle . finalizedEdition) (findReport (lineageReport view) (bookReports state))
        because = \case
            StatedReason why -> reasonToText why
            PolicyRoutine -> say PolicyRoutineWord
        relation = \case
            Original -> OriginalRelation
            Replaces i why -> ReplacesRelation (shown i) (reasonToText why)
            Restates i _ -> RestatesRelation (shown i)
            RetrospectivelyApplies i policy _ -> RetrospectiveRelation (shown i) (displayPolicyRef policy)
            Reclassifies i why -> ReclassifiesRelation (shown i) (reasonToText why)
        issued i =
            say (IssuedLine (T.show (issuedOn i)) (say (channelWord (channel i))) (recipient i))
                : [say (ReferenceLine r) | r <- toList (externalRef i)]
                    <> [say (NoteLine n) | n <- toList (issueNote i)]
        channelWord = \case
            Publication -> PublicationWord
            Submission -> SubmissionWord
            Delivery -> DeliveryWord
        effects = \case
            [] -> []
            rows ->
                say EffectsHeading
                    : renderTable
                        (map say [DecisionColumn, CodeColumn, NameColumn, EffectColumn])
                        [[d, compositionKey c, named c, yen amount] | (d, c, amount) <- rows]


yen :: Money -> Text
yen = groupDigits . minor


-- | 円だけの帳簿なので、最小単位で合計する。
total :: [(a, Money)] -> Text
total = groupDigits . sum . map (minor . snd)
