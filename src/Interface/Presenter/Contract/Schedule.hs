{- | プレゼンター：返済の予定（@owl schedule@、設計書 6.34.5・6.34.7）。

金額だけでなく、利息の計算の根拠・条件を決めた記録・対応付けた仕訳を示す。残りは契約上の額であり、
支払いを仕訳で確かめられるのは対応付けた回だけであることを必ず添える。
-}
module Interface.Presenter.Contract.Schedule
    ( presentScheduleList
    , presentComingPayments
    , presentWholeSchedule
    , presentPayments
    , presentComparison
    , warningTexts
    , nextText
    , endingText
    , balanceText
    , scheduleTitle
    , paymentLines
    , lineName
    , paymentStatusText
    , pastText
    , amendmentText
    , amendmentLine
    , marked
    , moneyText
    , roundingText
    , presentCandidates
    , scheduleDocument
    , scheduleNotes
    )
where

import Data.List (intersperse)
import Data.Maybe (fromMaybe, isJust)
import Data.Text (Text)
import Data.Time.Calendar (Day)

import Data.Map.Strict qualified as Map
import Data.Text qualified as T

import Application.Port.Resolve.Reference (displayContractIn, displayEntryIn, displayEvidenceIn)
import Domain.Book.State (BookState, bookContracts, bookEvidence, bookLedger, bookLegalRules)
import Domain.Contract
import Domain.Contract.CounterpartySchedule (CounterpartySchedule (..), RecordedSchedule (..))
import Domain.Contract.Schedule
import Domain.Contract.Settlement
import Domain.LegalRule (LegalRuleRef (..), findAdoptedRule)
import Domain.Shared.Id (Id, Kind (..))
import Domain.Shared.IdResolution (displayIdAmong)
import Domain.Shared.Money
import Domain.Shared.Reason (reasonToText)
import Interface.Catalog.Contract.Schedule
import Interface.Catalog.Journal.JournalList (groupDigits, moneyText)
import Interface.Catalog.Language (Language)
import Interface.Catalog.LegalRule.Review (ruleRefText)
import Interface.Presenter.History.Log (joinTexts)
import Interface.Presenter.LegalRule.Review (RuleBasisRow (..), presentRuleBasis)
import Interface.Presenter.Table (renderTable)
import Query.Export (ExportDocument (..), ExportFormat (..), ExportTable (..), ExportValue (..))
import Query.ScheduleView


-- | 契約ごとの、次の期日と残り。最後に、貸付と借入のそれぞれの合計を示す。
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
                    , sayColPayment
                    , sayColBalance
                    ]
                )
                (map row views)
                <> foldMap totals [Lent, Borrowed]
                <> [sayWarnOf lang (idOf view) warning | view <- views, warning <- warningTexts lang view]
                <> notes lang (foldMap (foldMap pure . nextLine) views)
        where
            totals one =
                [ sayTotalOf
                    lang
                    (total (foldMap both known))
                    (total (map snd known))
                    (sideText lang one)
                    (total (map fst known))
                | let
                    known = [due | view <- views, side (viewTerms view) == one, Just due <- [principalDue view]]
                , not (null known)
                ]
            both (within, beyond) = [within, beyond]
            total = moneyText lang . functionalMoney . sum . map minor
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
                , fromMaybe none (viewCounterpartyName view)
                , sideText lang (side (viewTerms view))
                , maybe none (dueText lang) next
                , yen (paymentOf <$> next)
                , yen (plannedBalance view)
                ]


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


headingLines :: Language -> BookState -> ScheduleView -> [Text]
headingLines lang state view =
    [ scheduleTitle lang state view
    , sayCounterparty lang (fromMaybe (sayNoValue lang) (viewCounterpartyName view))
    , case opening (viewTerms view) of
        AtInception day amount -> sayInception lang (money amount) (T.show day) sided
        CarriedIn day amount -> sayCarriedIn lang (money amount) (T.show day) sided
    ]
    where
        money = moneyText lang . toMoney
        sided = sideText lang (side (viewTerms view))


scheduleTitle :: Language -> BookState -> ScheduleView -> Text
scheduleTitle lang state view =
    sayTitle
        lang
        (displayContractIn (bookContracts state) (contractId (viewContract view)))
        (contractTitle (contractContent (viewContract view)))


answerLines :: Language -> ScheduleView -> [Text]
answerLines lang view = answerTexts lang view <> pastText lang view <> positionText lang view <> warningTexts lang view


-- | 次はいつ・いくらか、いつ終わるか、残りはいくらか。
answerTexts :: Language -> ScheduleView -> [Text]
answerTexts lang view = nextText lang view <> endingText lang view <> balanceText lang view


-- | 次の期日と金額。
nextText :: Language -> ScheduleView -> [Text]
nextText lang view = case viewLines view of
    Left _ -> [sayBrokenTerms lang]
    Right _ -> [maybe (sayFinished lang) next (nextLine view)]
    where
        money = moneyText lang
        next l =
            (case side (viewTerms view) of Lent -> sayNextReceived; Borrowed -> sayNextPaid)
                lang
                (money (paymentOf l))
                (marked lang l (dayText lang (dueOn l)))
                (money (interestAmount l))
                (money (principal l))


-- | 最後の期日と、そこまでの回数。
endingText :: Language -> ScheduleView -> [Text]
endingText lang view = case reverse (snd (comingLines view)) of
    final : before -> [sayEndsOn lang (length before + 1) (T.show (dueOn final))]
    [] -> []


-- | 基準の日の残りと、1 年以内・1 年超の内訳。
balanceText :: Language -> ScheduleView -> [Text]
balanceText lang view = foldMap said ((,) <$> plannedBalance view <*> principalDue view)
    where
        money = moneyText lang
        said (balance, (within, beyond)) =
            [sayBalanceNow lang (money balance) (money beyond) (T.show (viewReference view)) (money within)]


-- | 予定の注意の文。登録・変更の結果にも同じ文を示す。
warningTexts :: Language -> ScheduleView -> [Text]
warningTexts lang = map text . scheduleWarnings
    where
        text = \case
            FinalPaymentLarger final before ->
                sayWarnFinal lang (moneyText lang (paymentOf final)) (moneyText lang (paymentOf before))
            EndsEarlier planned agreed -> sayWarnEarly lang agreed planned
            MatchesLeftBehind count -> sayWarnLeftBehind lang count
            PaymentsDiffer count -> sayWarnDiffer lang count
            NewScheduleNeeded n -> sayWarnNewSchedule lang n


-- | 期日を過ぎた回のうち、支払いを仕訳で確かめられたもの。
pastText :: Language -> ScheduleView -> [Text]
pastText lang view = foldMap said (pastPayments view)
    where
        said past =
            [ sayPastSummary
                lang
                (moneyText lang (pastOutstanding past))
                (sum (pastCounts past))
                ( joinTexts
                    lang
                    [sayStatusCount lang n (paymentStatusText lang one) | (one, n) <- Map.toList (pastCounts past)]
                )
            ]


-- | 基準の日の終わりの、利息の見越し・繰延べ。
positionText :: Language -> ScheduleView -> [Text]
positionText lang view =
    [ (case positionKind position of Accrued -> sayAccruedNow; Unexpired _ -> sayUnexpiredNow)
        lang
        (moneyText lang (positionAmount position))
        (T.show (viewReference view))
    | position <- foldMap pure (viewPosition view)
    , minor (positionAmount position) > 0
    ]


paymentStatusText :: Language -> PaymentStatus -> Text
paymentStatusText lang = \case
    Planned -> sayStatusPlanned lang
    NotMatched -> sayStatusNotMatched lang
    AwaitsPosting -> sayStatusAwaits lang
    PartlyPaid -> sayStatusPartly lang
    Paid -> sayStatusPaid lang
    NeedsReview -> sayStatusReview lang


-- | 一回の、利息の理由と支払いの記録。
paymentLines :: Language -> BookState -> [Id 'KTx] -> ScheduleView -> PlannedLine -> [Text]
paymentLines lang state known view l =
    reasonLines lang known (statedLines lang state view l) (explainPayment view l)
        <> matchLines lang state known view l


-- | 相手方の予定表の金額を使う回の、予定表と計算した額。
statedLines :: Language -> BookState -> ScheduleView -> PlannedLine -> [Text]
statedLines lang state view l =
    foldMap
        ( \computed ->
            [ sayStatedReason lang (evidenceOf (replacedBy computed)) (replacedBy computed)
            , sayComputedReason
                lang
                (money (computedRemaining computed))
                (T.show (computedDueOn computed))
                (money (computedInterest computed))
                (money (computedPrincipal computed))
            ]
        )
        (computedFigure l)
    where
        money = moneyText lang
        evidenceOf n =
            joinTexts
                lang
                [ displayEvidenceIn (bookEvidence state) (scheduleEvidence (recordedSchedule r))
                | (r, _) <- viewStatements view
                , recordedNumber r == n
                ]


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


-- | 状態と、対応付けた仕訳・内訳・その根拠、予定との差。
matchLines :: Language -> BookState -> [Id 'KTx] -> ScheduleView -> PlannedLine -> [Text]
matchLines lang state known view l
    | status == Planned && null matches = []
    | otherwise =
        sayStateLine lang (paymentStatusText lang status)
            : map matchText matches
                <> [ sayStillToPay lang (yen (owedInterest left)) (yen (owedPrincipal left))
                   | status `elem` [PartlyPaid, AwaitsPosting, NeedsReview]
                   ]
                <> [ sayBeyondPlan lang (moneyText lang amount) (purposeText lang purpose)
                   | (purpose, amount) <- paidBeyondPlan view l
                   ]
    where
        matches = matchesOf view (lineKey l)
        status = paymentStatus view l
        left = stillOwed view l
        yen = moneyText lang . Money (currency (principal l))
        matchText m =
            let
                settlement = matchedSettlement m
                entry = displayEntryIn (bookLedger state) (settledBy settlement)
                tx = maybe (sayNotRecorded lang) (displayIdAmong known) (matchedIn m)
                shownDay = maybe (sayNoValue lang) T.show (matchedOn m)
                shownParts =
                    joinTexts
                        lang
                        [ sayPartOf lang (moneyText lang (toMoney (partAmount part))) (purposeText lang (partPurpose part))
                        | part <- foldMap pure (settlementParts settlement)
                        ]
                -- 引数の並び：根拠・日・仕訳・内訳・Tx
                detailed say = say lang (basisOf (settlementBasis settlement)) shownDay entry shownParts tx
            in
                case matchedStanding m of
                    MatchCounts -> detailed sayMatchCounts
                    MatchAwaitsPosting -> detailed sayMatchAwaits
                    MatchLapsed -> sayMatchLapsed lang entry tx
                    MatchUnsupported -> sayMatchUnsupported lang entry tx
        basisOf = \case
            AgreedInContract -> sayBasisContract lang
            AgreedByParties reason -> sayBasisAgreed lang (reasonToText reason)
            StatutoryOrder (LegalRuleRef i version _) ->
                sayBasisLaw lang case findAdoptedRule i version (bookLegalRules state) of
                    Just rule ->
                        let
                            row = presentRuleBasis lang rule
                        in
                            joinTexts lang [basisRule row, basisSource row, basisCheck row]
                    Nothing -> ruleRefText lang i version


purposeText :: Language -> SettlementPurpose -> Text
purposeText lang = \case
    Fees -> sayPurposeFees lang
    Interest -> sayPurposeInterest lang
    Principal -> sayPurposePrincipal lang


paymentTable :: Language -> ScheduleView -> [PlannedLine] -> [Text]
paymentTable lang view planned =
    renderTable
        ( map
            ($ lang)
            [ sayColLine
            , sayColDue
            , sayColPayment
            , sayColPlainPrincipal
            , sayColPlainInterest
            , sayColPlainBalance
            , sayColStatus
            ]
        )
        [ [ lineText lang (lineKey l)
          , dueText lang l
          , yen (paymentOf l)
          , yen (principal l)
          , yen (interestAmount l)
          , yen (remaining l)
          , paymentStatusText lang (paymentStatus view l)
          ]
        | l <- planned
        ]
    where
        yen = groupDigits . minor


-- | 利息の計算と、前の回から変わった理由、利率を決めた記録。題の額が計算と違うことがあるので、出どころを計算より先に示す。
reasonLines :: Language -> [Id 'KTx] -> [Text] -> PaymentExplanation -> [Text]
reasonLines lang known stated explanation =
    sayReasonTitle
        lang
        (T.show (dueOn l))
        (moneyText lang (interestAmount l))
        (lineName lang (lineKey l))
        : stated
            <> [sayComputed lang (basisText lang (calculation l))]
            <> foldMap comparison (explainedPrevious explanation)
            <> [ maybe
                    (sayRateByTerms lang (txText (explainedTermsIn explanation)))
                    ( \(AmendmentView recorded tx) ->
                        sayRateByChange
                            lang
                            (T.show (effectiveOn (recordedAmendment recorded)))
                            (reasonToText (amendmentReason recorded))
                            (txText tx)
                    )
                    (explainedRateChange explanation)
               ]
    where
        l = explainedLine explanation
        txText = maybe (sayNotRecorded lang) (displayIdAmong known)
        comparison before =
            let
                change = minor (interestAmount l) - minor (interestAmount before)
                amount = moneyText lang (Money (currency (interestAmount l)) (abs change))
                reasons = joinTexts lang (map differenceText (explainedDifferences explanation))
            in
                [ case compare change 0 of
                    GT -> sayDiffMore lang amount reasons
                    LT -> sayDiffLess lang amount reasons
                    EQ -> sayDiffSame lang
                ]
        differenceText = \case
            PrincipalDiffers a b -> sayDiffPrincipal lang (values yen b) (values yen a)
            RateDiffers a b -> sayDiffRate lang (values percentText b) (values percentText a)
            PeriodDiffers a b -> sayDiffDays lang (periodText b) (periodText a)
        -- 利息の期間の途中で変わったら、初めの値と、途中からの値（足し算に見せない）
        values :: (a -> Text) -> [a] -> Text
        values one ofPeriod = case map one ofPeriod of
            first : later@(_ : _) -> sayWithinPeriod lang first (joinTexts lang later)
            same -> T.concat same
        yen = groupDigits . minor
        periodText (months, days)
            | months == 0 = sayPeriodDays lang (T.show days)
            | otherwise = sayPeriodMonths lang (T.show days) months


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


-- | 何をどう変えたか。
amendmentText :: Language -> Amendment -> Text
amendmentText lang = \case
    TermsAmended _ (ChangeRate rate) -> sayChangeRate lang (percentText rate)
    TermsAmended _ (ChangeRepayment method') -> sayChangeRepayment lang (methodText lang method')
    TermsAmended _ (ChangeDueDates rule) -> sayChangeDues lang (dueRuleText lang rule)
    TermsAmended _ (ChangeInterest count method') -> sayChangeInterest lang (countText lang count) (roundingText lang method')
    PrincipalPrepaid _ (Prepayment amount effect whenPaid) ->
        sayPrepaid
            lang
            (moneyText lang (toMoney amount))
            ( case effect of
                KeepPayment -> sayKeepPayment lang
                ReducePayment each -> sayReducePayment lang (moneyText lang (toMoney each))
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
                    (fromMaybe (sayNoValue lang) (viewCounterpartyName view))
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
                , sayColStatus
                , sayColPaidInterest
                , sayColPaidPrincipal
                , sayColEntries
                , sayColStatedBy
                , sayColPrincipalDifference
                , sayColInterestDifference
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
            , ValueText (paymentStatusText lang (paymentStatus view l))
            , paid Interest l
            , paid Principal l
            , ValueText
                ( T.unwords
                    [ displayEntryIn (bookLedger state) (settledBy (matchedSettlement m))
                    | m <- matchesOf view (lineKey l)
                    , matchedStanding m == MatchCounts
                    ]
                )
            , maybe (ValueText T.empty) (ValueInteger . toInteger . replacedBy) (computedFigure l)
            , difference principal computedPrincipal l
            , difference interestAmount computedInterest l
            ]
        difference theirs ours l =
            maybe
                (ValueText T.empty)
                (\c -> ValueInteger (minor (theirs l) - minor (ours c)))
                (computedFigure l)
        paid purpose l =
            ValueInteger
                ( sum
                    [ settledFor purpose (matchedSettlement m)
                    | m <- matchesOf view (lineKey l)
                    , matchedStanding m == MatchCounts
                    ]
                )
        amount = ValueInteger . minor


-- | 予定の読み方の注意。画面と、書き出したときの知らせの両方に添える。
scheduleNotes :: Language -> ScheduleView -> [Text]
scheduleNotes lang = notes lang . either (const []) id . viewLines


-- | 文の中で回を指す言い方。
lineName :: Language -> LineKey -> Text
lineName lang = \case
    Installment n -> sayLineNumber lang n
    key -> lineText lang key


lineText :: Language -> LineKey -> Text
lineText lang = \case
    Installment n -> sayInstallment lang n
    OpeningInterest -> sayOpeningInterest lang
    PrepaymentLine _ -> sayPrepaymentLine lang


notes :: Language -> [PlannedLine] -> [Text]
notes lang shown = [sayNoteUncertain lang | any dueUncertain shown] <> [sayNoteUnmatched lang]


dueText :: Language -> PlannedLine -> Text
dueText lang l = marked lang l (T.show (dueOn l))


-- | 期日が動くかもしれない回の日付に印を付ける。
marked :: Language -> PlannedLine -> Text -> Text
marked lang l = if dueUncertain l then sayUncertainMark lang else id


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
