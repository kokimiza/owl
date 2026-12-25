-- | 残高と一つの記録の説明の行（設計書 11.3、FR-TRC-001）。
module Interface.Presenter.Traceability.Explain.Subject
    ( ExplainSubject (..)
    , ExplainRow (..)
    , presentExplainRows
    , plain
    , presentTraceTree
    , presentEntityExplanation
    , entityRows
    , presentBalanceExplanation
    , balanceRows
    )
where

import Data.Maybe (maybeToList)
import Data.Text (Text)

import Data.Text qualified as T

import Application.Port.Resolve.Reference (displayLineIn)
import Domain.Book (BookState, bookLedger)
import Domain.Book.Account (AccountId)
import Domain.Reporting (ReportRange (..))
import Domain.Shared.DateRange (rangeEnd, rangeStart)
import Domain.Shared.Id (displayId, displayPolicyRef)
import Domain.Shared.Ref (EntityRef (..))
import Interface.Catalog.Journal.JournalList (moneyText)
import Interface.Catalog.Language (Language)
import Interface.Catalog.Traceability.Explain
import Interface.Presenter.Traceability.Explain.Display
import Interface.Presenter.Traceability.Explain.Failure
import Interface.Presenter.Traceability.Explain.Line
import Query.Explanation
import Query.Traceability


-- | 説明の画面の対象：記録か、ある日の科目の残高。
data ExplainSubject
    = RecordSubject NodeRef
    | BalanceSubject AccountId ReportRange
    deriving stock (Eq, Show)


-- | 説明の一行と、その行から進める記録。
data ExplainRow = ExplainRow {
    rowText :: Text
    , rowTarget :: Maybe NodeRef
    }
    deriving stock (Eq, Show)


-- | 説明の画面の行。関係は相手の記録へ、残高の構成要素はその明細へ進める。
presentExplainRows :: Language -> BookState -> TraceProjection -> ExplainSubject -> [ExplainRow]
presentExplainRows lang state projection = \case
    RecordSubject ref -> either failed (entityRows lang state) (explainEntity projection ref)
    BalanceSubject account range -> either failed (balanceRows lang state) (explainBalance projection account (Just range))
    where
        failed e = [plain (presentTraceError lang state e)]


plain :: Text -> ExplainRow
plain line = ExplainRow line Nothing


presentTraceTree :: Language -> BookState -> Text -> TraceTree -> [Text]
presentTraceTree lang state heading tree =
    heading : treeLines 0 tree
    where
        display = displayNode state
        treeLines depth = \case
            TraceNode summary children ->
                (indent depth <> summaryLine lang display summary)
                    : concatMap
                        ( \(edge, child) ->
                            (indent (depth + 1) <> branchText lang <> edgeLine lang display edge)
                                : treeLines (depth + 1) child
                        )
                        children
            SeenAbove ref -> [indent depth <> seenAboveText lang (display ref)]
            Truncated count -> [indent depth <> truncatedText lang count]
        indent depth = T.concat (replicate depth (indentText lang))


presentEntityExplanation :: Language -> BookState -> EntityExplanation -> [Text]
presentEntityExplanation lang state = map rowText . entityRows lang state


entityRows :: Language -> BookState -> EntityExplanation -> [ExplainRow]
entityRows lang state explanation =
    map plain [explainHeadingText lang, summaryLine lang display (entitySummary explanation)]
        <> relationSection (outgoingHeadingText lang) edgeTo (entityOutgoing explanation)
        <> relationSection (incomingHeadingText lang) edgeFrom (entityIncoming explanation)
        <> map plain (provenanceLines lang display (entityProvenance explanation))
    where
        display = displayNode state
        relationSection heading other edges =
            plain heading
                : if null edges
                    then [plain (indentText lang <> noRelationsText lang)]
                    else
                        [ ExplainRow (indentText lang <> branchText lang <> edgeLine lang display edge) (Just (other edge))
                        | edge <- edges
                        ]


presentBalanceExplanation :: Language -> BookState -> BalanceExplanation -> [Text]
presentBalanceExplanation lang state = map rowText . balanceRows lang state


balanceRows :: Language -> BookState -> BalanceExplanation -> [ExplainRow]
balanceRows lang state explanation =
    map plain header
        <> [ ExplainRow
                (indentText lang <> branchText lang <> contributionLineText contribution)
                (Just (EntityNode (RefLine (contributionLine contribution))))
           | contribution <- balanceContributions explanation
           ]
        <> map plain (gapLines lang display (balanceGaps explanation))
    where
        header =
            [ explainHeadingText lang
            , T.unwords
                [ balanceAccountCode explanation
                , balanceAccountName explanation
                , labelAmount lang (balanceAmount explanation)
                ]
            ]
                <> maybeToList (rangeText <$> balanceRange explanation)
                <> [ T.unwords [debitLabelText lang, moneyText lang (balanceDebitTotal explanation)]
                   , T.unwords [creditLabelText lang, moneyText lang (balanceCreditTotal explanation)]
                   , contributionsLabelText lang
                   ]
        rangeText = \case
            AsOfDay day -> T.unwords [asOfLabelText lang, T.show day]
            During range -> countedPeriodText lang (T.show (rangeStart range)) (T.show (rangeEnd range))
        display = displayNode state
        lineOf = displayLineIn (bookLedger state)
        contributionLineText contribution =
            T.unwords $
                [ lineOf (contributionLine contribution)
                , T.show (contributionDate contribution)
                , moneyText lang (contributionAmount contribution)
                ]
                    <> [ T.unwords [policyLabelText lang, displayPolicyRef policy]
                       | policy <- contributionPolicies contribution
                       ]
                    <> [ T.unwords [recordedInLabelText lang, displayId (txRefId tx)]
                       | Just tx <- [contributionTx contribution]
                       ]
