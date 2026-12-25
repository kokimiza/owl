{- | プレゼンター：返済の予定（@owl schedule@、設計書 6.34.5・6.34.7）。

金額だけでなく、利息の計算の根拠と、条件を決めた記録を示す。契約上の予定であって、
実際の入出金とは照合していないことを必ず添える。
-}
module Interface.Presenter.Contract.Schedule
    ( presentScheduleList
    , presentLoanSchedule
    , presentCandidates
    , scheduleDocument
    , scheduleNotes
    )
where

import Data.List (intersperse)
import Data.Text (Text)
import Data.Time.Calendar (Day)

import Data.Text qualified as T

import Application.Port.Resolve.Reference (displayContractIn, displayEvidenceIn)
import Domain.Book.State (BookState, bookContracts, bookEvidence)
import Domain.Contract
import Domain.Contract.Schedule
import Domain.Shared.Id (Id, Kind (..))
import Domain.Shared.IdResolution (displayIdAmong)
import Domain.Shared.Money
import Domain.Shared.Reason (reasonToText)
import Interface.Catalog.Contract.Schedule
import Interface.Catalog.Journal.JournalList (groupDigits, moneyText)
import Interface.Catalog.Language (Language)
import Interface.Presenter.History.Log (joinTexts)
import Interface.Presenter.Table (renderTable)
import Query.Export (ExportDocument (..), ExportFormat (..), ExportTable (..), ExportValue (..))
import Query.ScheduleView


-- | 契約ごとの、次の期日と残り。
presentScheduleList :: Language -> BookState -> Day -> [ScheduleView] -> [Text]
presentScheduleList lang state day = \case
    [] -> [sayEmpty lang]
    views ->
        sayListHeading lang (T.show day)
            : renderTable
                ( map
                    ($ lang)
                    [ sayColContract
                    , sayColTitle
                    , sayColCounterparty
                    , sayColSide
                    , sayColNext
                    , sayColPrincipal
                    , sayColInterest
                    , sayColPayment
                    , sayColBalance
                    , sayColWithin
                    , sayColBeyond
                    ]
                )
                (map row views)
                <> [sayBroken lang (idOf view) | view <- views, Left _ <- [viewLines view]]
                <> notes lang (foldMap (foldMap pure . nextLine) views)
    where
        idOf = displayContractIn (bookContracts state) . contractId . viewContract
        none = sayNoValue lang
        yen = maybe none (groupDigits . minor)
        row view =
            let
                next = nextLine view
            in
                [ idOf view
                , contractTitle (contractContent (viewContract view))
                , maybe none id (viewCounterpartyName view)
                , sideText lang (side (viewTerms view))
                , maybe none (dueText lang) next
                , yen (principal <$> next)
                , yen (interestAmount <$> next)
                , yen (paymentOf <$> next)
                , yen (plannedBalance view)
                , yen (fst <$> principalDue view)
                , yen (snd <$> principalDue view)
                ]


-- | 一つの契約の条件・変更・全回と根拠。
presentLoanSchedule :: Language -> BookState -> [Id 'KTx] -> ScheduleView -> [Text]
presentLoanSchedule lang state known view =
    [ sayTitle
        lang
        (displayContractIn (bookContracts state) (contractId contract))
        (contractTitle (contractContent contract))
    , sayCounterparty lang (maybe (sayNoValue lang) id (viewCounterpartyName view))
    , case opening terms of
        AtInception day amount -> sayInception lang (moneyText lang (toMoney amount)) (T.show day) (sideText lang (side terms))
        CarriedIn day amount -> sayCarriedIn lang (moneyText lang (toMoney amount)) (T.show day) (sideText lang (side terms))
    ]
        <> [sayRate lang (percentText rate) | (_, rate) <- foldMap pure (rates terms)]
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
                else sayChanges lang : map changeText (viewAmendments view)
           )
        <> case viewLines view of
            Left _ -> [sayBroken lang (displayContractIn (bookContracts state) (contractId contract))]
            Right planned ->
                T.empty
                    : renderTable
                        ( map
                            ($ lang)
                            [ sayColLine
                            , sayColDue
                            , sayColPrincipal
                            , sayColInterest
                            , sayColPayment
                            , sayColBalance
                            , sayColBasis
                            ]
                        )
                        (map row planned)
                        <> [T.empty, maybe (sayFinished lang) nextText (nextLine view)]
                        <> notes lang planned
    where
        contract = viewContract view
        terms = viewTerms view
        convention = interest terms
        txText = maybe (sayNoValue lang) (displayIdAmong known)
        money = moneyText lang
        nextText l =
            sayNext lang (money (paymentOf l)) (dueText lang l) (money (interestAmount l)) (money (principal l))
        row l =
            [ lineText lang (lineKey l)
            , dueText lang l
            , yen (principal l)
            , yen (interestAmount l)
            , yen (paymentOf l)
            , yen (remaining l)
            , basisText lang (calculation l)
            ]
        yen = groupDigits . minor
        changeText (AmendmentView recorded tx) =
            sayChangeLine
                lang
                (whatChanged (recordedAmendment recorded))
                (T.show (effectiveOn (recordedAmendment recorded)))
                (reasonToText (amendmentReason recorded))
                (txText tx)
        whatChanged = \case
            TermsAmended _ (ChangeRate rate) -> sayChangeRate lang (percentText rate)
            TermsAmended _ (ChangeRepayment method') -> sayChangeRepayment lang (methodText lang method')
            TermsAmended _ (ChangeDueDates rule) -> sayChangeDues lang (dueRuleText lang rule)
            TermsAmended _ (ChangeInterest count method') -> sayChangeInterest lang (countText lang count) (roundingText lang method')
            PrincipalPrepaid _ (Prepayment amount effect whenPaid) ->
                sayPrepaid
                    lang
                    (money (toMoney amount))
                    ( case effect of
                        KeepPayment -> sayKeepPayment lang
                        ReducePayment each -> sayReducePayment lang (money (toMoney each))
                    )
                    ( case whenPaid of
                        PayWithPrepayment -> sayPayNow lang
                        PayOnNextDue -> sayPayNext lang
                    )


-- | 語に合う契約が一つに決まらないときの候補。
presentCandidates :: Language -> BookState -> Text -> [ScheduleView] -> [Text]
presentCandidates lang state word = \case
    [] -> [sayNotFound lang word]
    views ->
        sayCandidates lang word
            : [ sayCandidate
                    lang
                    (maybe (sayNoValue lang) id (viewCounterpartyName view))
                    (displayContractIn (bookContracts state) (contractId (viewContract view)))
                    (contractTitle (contractContent (viewContract view)))
              | view <- views
              ]


-- | 全回を一行ずつの表にする。金額は桁区切りのない数、計算できなければその理由。
scheduleDocument :: Language -> BookState -> ScheduleView -> Either Text ExportDocument
scheduleDocument lang state view = case viewLines view of
    Left _ -> Left (sayBroken lang ident)
    Right planned ->
        Right
            ExportDocument {
                documentKind = scheduleDocumentKind
                , documentFormat = ExportCsv
                , documentTable = Just (ExportTable headers headers (map row planned))
                , documentJson = Nothing
                , documentText = Nothing
                , documentRows = Just (length planned)
                , documentOmissions = []
                }
    where
        ident = displayContractIn (bookContracts state) (contractId (viewContract view))
        headers =
            map
                ($ lang)
                [ sayColContract
                , sayColTitle
                , sayColLine
                , sayColDue
                , sayColMayMove
                , sayColPrincipal
                , sayColInterest
                , sayColPayment
                , sayColBalance
                , sayColBasis
                ]
        row l =
            [ ValueText ident
            , ValueText (contractTitle (contractContent (viewContract view)))
            , ValueText (lineText lang (lineKey l))
            , ValueText (T.show (dueOn l))
            , ValueBool (dueUncertain l)
            , amount (principal l)
            , amount (interestAmount l)
            , amount (paymentOf l)
            , amount (remaining l)
            , ValueText (basisText lang (calculation l))
            ]
        amount = ValueInteger . minor


-- | 予定の読み方の注意。画面と、書き出したときの知らせの両方に添える。
scheduleNotes :: Language -> ScheduleView -> [Text]
scheduleNotes lang = notes lang . either (const []) id . viewLines


lineText :: Language -> LineKey -> Text
lineText lang = \case
    Installment n -> sayInstallment lang n
    OpeningInterest -> sayOpeningInterest lang
    PrepaymentLine _ -> sayPrepaymentLine lang


notes :: Language -> [PlannedLine] -> [Text]
notes lang shown = [sayNoteUncertain lang | any dueUncertain shown] <> [sayNoteUnmatched lang]


dueText :: Language -> PlannedLine -> Text
dueText lang l = (if dueUncertain l then sayUncertainMark lang else id) (T.show (dueOn l))


sideText :: Language -> FinancingSide -> Text
sideText lang = \case
    Lent -> sayLent lang
    Borrowed -> sayBorrowed lang


methodText :: Language -> RepaymentMethod -> Text
methodText lang = \case
    LevelPayment amount -> sayLevelPayment lang (moneyText lang (toMoney amount))
    LevelPrincipal amount -> sayLevelPrincipal lang (moneyText lang (toMoney amount))
    Bullet -> sayBullet lang


dueRuleText :: Language -> DueDateRule -> Text
dueRuleText lang rule =
    sayDueRule
        lang
        ( case dueDay rule of
            SameDayOfMonth -> saySameDay lang
            EndOfMonth -> sayMonthEnd lang
        )
        (T.show (firstDueOn rule))
        ( case holidayRule rule of
            KeepDueDate -> sayHolidayKeep lang
            PreviousBusinessDay -> sayHolidayPrevious lang
            NextBusinessDay -> sayHolidayNext lang
            NextBusinessDayInMonth -> sayHolidayInMonth lang
        )
        (cycleInMonths rule)
        (numberOfDues rule)


countText :: Language -> DayCount -> Text
countText lang = \case
    Daily basis ends moved ->
        sayDaily
            lang
            (yearText basis)
            ( case ends of
                ExcludeLastDay -> sayEndsFirst lang
                ExcludeFirstDay -> sayEndsLast lang
                IncludeBothDays -> sayEndsBoth lang
                ExcludeBothDays -> sayEndsNeither lang
            )
            ( case moved of
                CountToMovedDate -> sayCountToMoved lang
                CountToOriginalDate -> sayCountToOriginal lang
            )
    Monthly basis -> sayMonthly lang (yearText basis)
    where
        yearText = \case
            Over365 -> sayOver365 lang
            OverActualYear -> sayOverActual lang


timingText :: Language -> InterestTiming -> Text
timingText lang = \case
    InArrears -> sayArrears lang
    InAdvance -> sayAdvance lang


roundingText :: Language -> RoundingMethod -> Text
roundingText lang = \case
    Down -> sayRoundDown lang
    Up -> sayRoundUp lang
    HalfUp -> sayRoundHalfUp lang
    HalfEven -> sayRoundHalfEven lang


-- | 元本 × 利率 × 期間の区間ごとの式と、丸める前の値・端数処理。
basisText :: Language -> LineCalculation -> Text
basisText lang (LineCalculation parts figure)
    | null counted = sayNoInterest lang
    | otherwise =
        sayBasis
            lang
            (decimalText exactPlaces (exact figure))
            (T.intercalate plusSign (map part counted))
            (roundingText lang (method figure))
    where
        counted = filter ((> 0) . yearFraction) parts
        exactPlaces = 4
        part s =
            saySegment
                lang
                (groupDigits (minor (segmentPrincipal s)))
                (lengthText s)
                (percentText (segmentRate s))
        lengthText s = case lengths s of
            [one] -> one
            several -> sayBracketed lang (T.concat (intersperse plusSign several))
        lengths s =
            [sayMonths lang (segmentMonths s) | segmentMonths s > 0]
                <> case segmentBasis s of
                    Over365 ->
                        [ sayDays lang (T.show (segmentDays s + segmentLeapDays s)) 365
                        | segmentDays s + segmentLeapDays s > 0
                        ]
                    OverActualYear ->
                        [sayDays lang (T.show (segmentDays s)) 365 | segmentDays s > 0]
                            <> [sayDays lang (T.show (segmentLeapDays s)) 366 | segmentLeapDays s > 0]
