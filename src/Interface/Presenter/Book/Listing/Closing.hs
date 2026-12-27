-- | 知っていた事実と、締めの検証
module Interface.Presenter.Book.Listing.Closing
    ( presentKnownFacts
    , presentClosingCheck
    , checkTable
    )
where

import Data.Text (Text)
import Data.Time.Calendar (Day)

import Data.Text qualified as T

import Application.Port.Resolve.Reference
import Domain.Book
import Domain.Shared.Check
import Domain.Shared.Reason (reasonToText)
import Domain.Shared.TaxPeriod (taxPeriodText)
import Interface.Catalog.Cli.Listing
import Interface.Catalog.Language (Language)
import Interface.Presenter.Book.Listing.Common
import Interface.Presenter.Table (renderTable)
import Interface.Presenter.Traceability.Explain
import Query.History (KnownFact (..))
import Query.Traceability

import Domain.Fact qualified as Fact


-- 知っていた事実・締め -------------------------------------------------------

presentKnownFacts :: Language -> BookState -> Day -> [KnownFact] -> [Text]
presentKnownFacts lang state day known =
    say lang (AsOfNote (T.show day))
        : table lang [IdColumn, RevisionColumn, LabelColumn, KnownColumn] (map row known)
            <> [say lang KnownNote]
    where
        row = \case
            KnownRevision i r ->
                [ displayFactIn (bookFacts state) i
                , T.show (Fact.revisionNumber r)
                , Fact.description (Fact.revisionContent r)
                , knownDay (Fact.revisionKnownOn r)
                ]
            KnownRetraction i reason on -> [displayFactIn (bookFacts state) i, say lang NoValue, reasonToText reason, knownDay on]
            KnownErrorAssessment i on ->
                [displayAssessmentIn (bookAssessments state) i, say lang NoValue, say lang NoValue, knownDay on]


-- | 締めの検証の結果。状態は語で示す（UX-009）。
presentClosingCheck :: Language -> BookState -> [CheckResult] -> [Text]
presentClosingCheck lang state checks =
    checkTable lang state checks
        <> [say lang (if any (isBlocking . checkStatus) checks then ClosingBlocked else ClosingReady)]
        <> [say lang ClosingAcknowledge | any (requiresAcknowledgement . checkStatus) checks]


-- | 検証ごとの状態と該当事項。該当のない検証も、未検証・対象外と区別するために示す（21.3）。
checkTable :: Language -> BookState -> [CheckResult] -> [Text]
checkTable lang state checks =
    renderTable
        (map (say lang) [CheckIdColumn, StatusColumn, LabelColumn, FindingsColumn])
        [ [ checkId c
          , say lang case checkStatus c of
                Passed -> PassedCheck
                Info -> InfoCheck
                Warning -> WarningCheck
                Error -> ErrorCheck
                NotChecked -> UncheckedCheck
                NotApplicable -> NotApplicableCheck
          , maybe mempty (checkText lang) (checkName (checkId c))
          , joinedText (foldMap found (checkFindings c))
          ]
        | c <- checks
        ]
    where
        found = \case
            Finding refs -> map (displayNode state . EntityNode) refs
            TaxAssessmentFinding i -> [displayTaxAssessmentIn (bookTax state) i]
            TaxPeriodFinding period -> [taxPeriodText period]
