-- | 一回の利息の理由と、対応付けた仕訳
module Interface.Presenter.Contract.Schedule.Payment
    ( paymentLines
    , statedLines
    , matchLines
    , paymentTable
    , reasonLines
    )
where

import Data.Text (Text)

import Data.Text qualified as T

import Application.Port.Resolve.Reference (displayEntryIn, displayEvidenceIn)
import Domain.Book.State (BookState, bookEvidence, bookLedger, bookLegalRules)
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
import Interface.Presenter.Contract.Schedule.Words
import Interface.Presenter.History.Log (joinTexts)
import Interface.Presenter.LegalRule.Review (RuleBasisRow (..), presentRuleBasis)
import Interface.Presenter.Table (renderTable)
import Query.ScheduleView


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
