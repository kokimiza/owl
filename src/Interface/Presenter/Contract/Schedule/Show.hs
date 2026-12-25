-- | 一つの契約の予定・条件・相手方の予定表との差
module Interface.Presenter.Contract.Schedule.Show
    ( presentComingPayments
    , presentWholeSchedule
    , presentPayments
    , presentComparison
    , termsLines
    , amendmentLine
    )
where

import Data.Maybe (isJust)
import Data.Text (Text)

import Data.Text qualified as T

import Application.Port.Resolve.Reference (displayContractIn, displayEvidenceIn)
import Domain.Book.State (BookState, bookContracts, bookEvidence)
import Domain.Contract
import Domain.Contract.CounterpartySchedule (CounterpartySchedule (..), RecordedSchedule (..))
import Domain.Contract.Schedule
import Domain.Shared.Id (Id, Kind (..))
import Domain.Shared.IdResolution (displayIdAmong)
import Domain.Shared.Money
import Domain.Shared.Reason (reasonToText)
import Interface.Catalog.Contract.Schedule
import Interface.Catalog.Journal.JournalList (groupDigits)
import Interface.Catalog.Language (Language)
import Interface.Presenter.Contract.Schedule.Answer
import Interface.Presenter.Contract.Schedule.Payment
import Interface.Presenter.Contract.Schedule.Words
import Interface.Presenter.History.Log (joinTexts)
import Interface.Presenter.Table (renderTable)
import Query.ScheduleView


-- | 答え（次の期日・残り・注意）、近い回、次の回の理由。残りは件数だけを示す（UX-006）。
presentComingPayments :: Language -> BookState -> [Id 'KTx] -> ScheduleView -> [Text]
presentComingPayments lang state known view =
    headingLines lang state view
        <> answerLines lang view
        <> case viewLines view of
            Left _ -> []
            Right _ ->
                [T.empty]
                    <> [sayPastCount lang (length past) | not (null past)]
                    <> (if null coming then [] else paymentTable lang view shownLines)
                    <> [sayLaterCount lang later | later > 0]
                    <> foldMap (\l -> T.empty : paymentLines lang state known view l) (nextLine view)
                    <> [T.empty, sayMoreHint lang ident, sayReasonHint lang ident]
        <> scheduleNotes lang view
    where
        ident = displayContractIn (bookContracts state) (contractId (viewContract view))
        (past, coming) = comingLines view
        (shownLines, rest) = splitAt comingLimit coming
        later = length rest
        comingLimit = 12


-- | 条件・変更・全部の回。
presentWholeSchedule :: Language -> BookState -> [Id 'KTx] -> ScheduleView -> [Text]
presentWholeSchedule lang state known view =
    headingLines lang state view
        <> termsLines lang state known view
        <> answerLines lang view
        <> either (const []) (\planned -> T.empty : paymentTable lang view planned) (viewLines view)
        <> [ T.empty
           , sayReasonHint lang (displayContractIn (bookContracts state) (contractId (viewContract view)))
           ]
        <> scheduleNotes lang view


-- | 指した回の理由。回の番号か期日で指し、同じ日に繰上返済があれば両方を示す。
presentPayments
    :: Language -> BookState -> [Id 'KTx] -> ScheduleView -> PaymentChoice -> Either [Text] [Text]
presentPayments lang state known view wanted = case filter chosen (either (const []) id (viewLines view)) of
    [] -> Left [sayNoPayment lang (either T.show T.show wanted)]
    found ->
        Right
            ( headingLines lang state view
                <> foldMap
                    (\l -> T.empty : paymentTable lang view [l] <> paymentLines lang state known view l)
                    found
                <> notes lang found
            )
    where
        chosen l = case wanted of
            Left n -> lineKey l == Installment n
            Right day -> dueOn l == day


-- | 相手方の予定表と、計算が違う回（PS9）。
presentComparison :: Language -> BookState -> [Id 'KTx] -> ScheduleView -> [Text]
presentComparison lang state known view =
    headingLines lang state view
        <> foldMap statement (viewStatements view)
        <> if all (isJust . withdrawnFor . fst) (viewStatements view)
            then [sayNoStatement lang]
            else
                [sayWarnNewSchedule lang n | n <- take 1 (viewSuperseded view)]
                    <> (T.empty : comparison (differingLines view))
    where
        statement (r, tx) =
            sayStatementLine
                lang
                (T.show (scheduleMadeOn (recordedSchedule r)))
                (displayEvidenceIn (bookEvidence state) (scheduleEvidence (recordedSchedule r)))
                (recordedNumber r)
                (maybe (sayNotRecorded lang) (displayIdAmong known) tx)
                : [sayStatementWithdrawn lang (reasonToText reason) | reason <- foldMap pure (withdrawnFor r)]
        comparison = \case
            [] -> [sayNoDifference lang]
            differing ->
                renderTable
                    ( map
                        ($ lang)
                        [ sayColLine
                        , sayColDue
                        , sayColComputed
                        , sayColPlainPrincipal
                        , sayColComputed
                        , sayColDifference
                        , sayColPlainInterest
                        , sayColComputed
                        , sayColDifference
                        , sayColBalanceDifference
                        ]
                    )
                    [ [ lineText lang (lineKey l)
                      , T.show (dueOn l)
                      , T.show (computedDueOn computed)
                      ]
                        <> against (principal l) (computedPrincipal computed)
                        <> against (interestAmount l) (computedInterest computed)
                        <> [signedText (minor (remaining l) - minor (computedRemaining computed))]
                    | (l, computed) <- differing
                    ]
                    <> [T.empty, sayCompareNote lang]
        against theirs ours = [yen theirs, yen ours, signedText (minor theirs - minor ours)]
        yen = groupDigits . minor


termsLines :: Language -> BookState -> [Id 'KTx] -> ScheduleView -> [Text]
termsLines lang state known view =
    [sayRate lang (percentText rate) | (_, rate) <- foldMap pure (rates terms)]
        <> [ sayRepayment lang (methodText lang (repayment terms))
           , sayDues lang (dueRuleText lang (dueDates terms))
           , sayConvention
                lang
                (countText lang (dayCount convention))
                (roundingText lang (rounding convention))
                (timingText lang (timing convention))
           , sayRecordedIn lang (txText (viewAgreedIn view))
           , sayEvidence lang case contractEvidence contract of
                [] -> sayNoEvidence lang
                linked -> joinTexts lang (map (displayEvidenceIn (bookEvidence state)) linked)
           ]
        <> ( if null (viewAmendments view)
                then []
                else sayChanges lang : map (amendmentLine lang known) (viewAmendments view)
           )
    where
        contract = viewContract view
        terms = viewTerms view
        convention = interest terms
        txText = maybe (sayNotRecorded lang) (displayIdAmong known)


-- | 変更の日・内容・理由・記録した Tx。
amendmentLine :: Language -> [Id 'KTx] -> AmendmentView -> Text
amendmentLine lang known (AmendmentView recorded tx) =
    sayChangeLine
        lang
        (amendmentText lang (recordedAmendment recorded))
        (T.show (effectiveOn (recordedAmendment recorded)))
        (reasonToText (amendmentReason recorded))
        (maybe (sayNotRecorded lang) (displayIdAmong known) tx)
