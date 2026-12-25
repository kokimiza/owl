-- | 返済の予定の読み取りモデル（設計書 6.34.5）。
module Query.ScheduleViewSpec (spec) where

import Data.Foldable (for_, toList)
import Data.List.NonEmpty (NonEmpty (..), nonEmpty)
import Data.Maybe (isJust)
import Data.Time.Calendar (Day)
import Test.Hspec

import Data.Map.Strict qualified as Map

import Domain.Contract (RecordedAmendment (..))
import Domain.Contract.Schedule
import Domain.Contract.Settlement
import Domain.Shared.Money (Money (..), RoundingMethod (..))
import Query.ScheduleView
import Support.Fixtures
import Support.History (History (..), richHistory)
import Support.LoanView


viewsAt :: Day -> Maybe Day -> IO [ScheduleView]
viewsAt today asOf = do
    history <- richHistory
    pure
        ( scheduleViews
            today
            asOf
            [(header, toList events) | (header, events) <- historyTxs history]
            (historyState history)
        )


loanAt :: Day -> Maybe Day -> IO ScheduleView
loanAt today asOf = viewsAt today asOf >>= expectSingle
    where
        expectSingle = \case
            [view] -> pure view
            views -> fail ("expected one loan, got " <> show (length views))


-- 見本：100 万円を 2027-01-31 に貸し、月末ごとに 25 万円。2027-03-01 に利率を変え、2027-03-31 に 10 万円を繰上返済
spec :: Spec
spec = describe "6.34.5 返済の予定" $ do
    it
        "FR-SCH-009 answers when and how much the next payment is, counting a payment due today as unpaid"
        $ do
            onDue <- loanAt (day 2027 2 28) Nothing
            fmap (\l -> (dueOn l, paymentOf l)) (nextLine onDue) `shouldBe` Just (day 2027 2 28, yen 252800)
            plannedBalance onDue `shouldBe` Just (yen 1000000)
            nextDay <- loanAt (day 2027 3 1) Nothing
            fmap dueOn (nextLine nextDay) `shouldBe` Just (day 2027 3 31)
            plannedBalance nextDay `shouldBe` Just (yen 750000)
    it "does not show a balance before the loan is made, or a payment after the last one" $ do
        early <- loanAt (day 2027 1 30) Nothing
        plannedBalance early `shouldBe` Nothing
        late <- loanAt (day 2028 1 1) Nothing
        (nextLine late, plannedBalance late, principalDue late)
            `shouldBe` (Nothing, Just (yen 0), Just (yen 0, yen 0))
    it "FR-SCH-009 splits the principal at one year from the reference day, that day included" $ do
        split <- loanAt (day 2026 5 31) Nothing
        principalDue split `shouldBe` Just (yen 1000000, yen 0)
        earlier <- loanAt (day 2026 5 30) Nothing
        fmap (minor . snd) (principalDue earlier) `shouldBe` Just 150000
    it "FR-SCH-009 totals the principal due of loans made, apart from money borrowed" $ do
        view <- loanAt (day 2026 5 30) Nothing
        let
            borrowed = view {viewTerms = (viewTerms view) {side = Borrowed}}
            broken = view {viewLines = Left []}
        totalPrincipalDue Lent [view, borrowed, view, broken] `shouldBe` Just (yen 1700000, yen 300000)
        totalPrincipalDue Borrowed [view, broken] `shouldBe` Nothing
    it "PS3 marks a change of terms on the one payment it first affects, the day it falls due included" $ do
        view <- loanAt (day 2027 12 31) Nothing
        let
            markedDays v = [dueOn l | l <- either (const []) id (viewLines v), Map.member (lineKey l) (amendmentsByLine v)]
            movedTo on =
                view {
                    viewAmendments =
                        [ change {viewAmendment = recorded {recordedAmendment = TermsAmended on changed}}
                        | change <- viewAmendments view
                        , let
                            recorded = viewAmendment change
                        , TermsAmended _ changed <- [recordedAmendment recorded]
                        ]
                    }
        -- 2027-03-01 の利率の変更は、次に期日の来る 3 月末の回だけに付く
        markedDays view `shouldBe` [day 2027 3 31]
        markedDays (movedTo (day 2027 2 28)) `shouldBe` [day 2027 2 28]
    it "PS3 as of a past day, uses only the changes in effect by then" $ do
        now <- loanAt (day 2027 12 31) Nothing
        length (viewAmendments now) `shouldBe` 2
        past <- loanAt (day 2027 12 31) (Just (day 2027 2 28))
        length (viewAmendments past) `shouldBe` 0
        viewReference past `shouldBe` day 2027 2 28
        fmap length (viewLines past) `shouldBe` Right 4
        between <- loanAt (day 2027 12 31) (Just (day 2027 3 1))
        length (viewAmendments between) `shouldBe` 1
    it "FR-TRC-013 names the transaction that recorded the terms and each change" $ do
        view <- loanAt (day 2027 2 1) Nothing
        let
            recorded = viewAgreedIn view : map viewAmendedIn (viewAmendments view)
        all isJust recorded `shouldBe` True
        length (foldr (\x seen -> if x `elem` seen then seen else x : seen) [] recorded) `shouldBe` 3
    it "finds a loan by part of its title" $ do
        views <- viewsAt (day 2027 2 1) Nothing
        length (matchingSchedules "運転資金" views) `shouldBe` 1
        length (matchingSchedules "設備" views) `shouldBe` 0
    describe "FR-SCH-002 注意と理由" $ do
        it "warns that the last payment swells when the rate rises but the payment does not" $ do
            let
                raised = thirtyFiveYearLoan [RateRaised]
            [ (minor (paymentOf final), minor (paymentOf former))
              | FinalPaymentLarger final former <- scheduleWarnings raised
              ]
                `shouldBe` [(2718708, 91856)]
            scheduleWarnings (thirtyFiveYearLoan []) `shouldBe` []
        it "does not warn about the last payment when the principal is due at maturity" $
            scheduleWarnings (loanWith Bullet 12 []) `shouldBe` []
        it
            "warns that a loan ends before its agreed number of payments, unless a prepayment was meant to shorten it"
            $ do
                scheduleWarnings (loanWith (LevelPrincipal (jpy 10000000)) 12 []) `shouldBe` [EndsEarlier 3 12]
                scheduleWarnings (loanWith (LevelPrincipal (jpy 2500000)) 12 [Shortened]) `shouldBe` []
        it "explains why the interest differs from the payment before, and which change set the rate" $ do
            view <- loanAt (day 2027 3 1) Nothing
            let
                explained = map (explainPayment view) (either (const []) id (viewLines view))
                numbered n = [e | e <- explained, lineKey (explainedLine e) == Installment n]
            map explainedPrevious (numbered 1) `shouldBe` [Nothing]
            concatMap explainedDifferences (numbered 1) `shouldBe` []
            [d | d@(PeriodDiffers _ _) <- concatMap explainedDifferences (numbered 2)]
                `shouldBe` [PeriodDiffers (0, 28) (0, 31)]
            [d | d@(PrincipalDiffers _ _) <- concatMap explainedDifferences (numbered 2)]
                `shouldBe` [PrincipalDiffers [yen 1000000] [yen 750000]]
            map (isJust . explainedRateChange) (numbered 1 <> numbered 2) `shouldBe` [False, True]

    describe "FR-SCH-006 回の状態と対応付けた仕訳" $ do
        let
            total = yen 252800
            half = [(Interest, 1000), (Principal, 100000)]
            whole = [(Interest, 2800), (Principal, 250000)]
            statusOf view = [paymentStatus view l | l <- either (const []) id (viewLines view), lineKey l == Installment 1]
        it "a payment is paid only by posted entries that cover both its interest and its principal" $ do
            let
                today = day 2027 3 1
            for_
                [ ([], NotMatched)
                , ([(MatchAwaitsPosting, whole)], AwaitsPosting)
                , ([(MatchCounts, half)], PartlyPaid)
                , ([(MatchCounts, half), (MatchAwaitsPosting, [(Principal, 1)])], AwaitsPosting)
                , ([(MatchCounts, half), (MatchCounts, [(Interest, 1800), (Principal, 150000)])], Paid)
                , ([(MatchCounts, [(Interest, 252800)])], PartlyPaid)
                , ([(MatchCounts, [(Principal, 250000)])], PartlyPaid)
                , ([(MatchLapsed, whole)], NotMatched)
                , ([(MatchUnsupported, whole)], NeedsReview)
                , ([(MatchCounts, whole), (MatchUnsupported, [(Principal, 1)])], NeedsReview)
                ]
                \(matches, expected) -> (matches, statusOf (matching today matches)) `shouldBe` (matches, [expected])
            -- 期日の当日は、まだ過ぎていない
            statusOf (matching (day 2027 2 28) []) `shouldBe` [Planned]
        it
            "FR-SCH-009 the next payment skips one already paid, and the past is summed only when not confirmed"
            $ do
                let
                    paidEarly = matching (day 2027 2 1) [(MatchCounts, whole)]
                fmap lineKey (nextLine paidEarly) `shouldBe` Just (Installment 2)
                fmap paymentOf (nextLine (matching (day 2027 2 1) [])) `shouldBe` Just total
                pastPayments paidEarly `shouldBe` Nothing
                pastPayments (matching (day 2027 3 1) [(MatchCounts, half)])
                    `shouldBe` Just (PastPayments (Map.singleton PartlyPaid 1) (yen 151800))
        it "PS2 shows what was paid beyond the schedule instead of changing the schedule" $ do
            let
                more = matching (day 2027 3 1) [(MatchCounts, [(Fees, 500), (Interest, 3000), (Principal, 250000)])]
            [paidBeyondPlan more l | l <- either (const []) id (viewLines more), lineKey l == Installment 1]
                `shouldBe` [[(Fees, yen 500), (Interest, yen 200)]]
            viewLines more `shouldBe` viewLines (matching (day 2027 3 1) [])
        it "warns of entries matched to a payment that a change removed" $ do
            let
                view = matching (day 2027 3 1) []
                stranded standing = view {viewMatches = Map.singleton (Installment 9) [matched standing [(Principal, 1)]]}
            scheduleWarnings (stranded MatchCounts) `shouldBe` [MatchesLeftBehind 1]
            scheduleWarnings (stranded MatchLapsed) `shouldBe` []
        it "FR-TRC-013 reads the entry as it is now, and names the transaction that matched it" $ do
            view <- loanAt (day 2027 3 1) Nothing
            [(matchedOn m, matchedStanding m, isJust (matchedIn m)) | m <- matchesOf view (Installment 1)]
                `shouldBe` [(Just (day 2027 2 28), MatchAwaitsPosting, True)]
            statusOf view `shouldBe` [AwaitsPosting]
        it "as of a day before the entry, does not show it" $ do
            view <- loanAt (day 2027 12 31) (Just (day 2027 2 27))
            Map.size (viewMatches view) `shouldBe` 0
        it "6.34.4 keeps the interest accrued by the reference day" $ do
            view <- loanAt (day 2027 2 10) Nothing
            fmap positionAmount (viewPosition view) `shouldBe` Just (yen 1000)
            finished <- loanAt (day 2028 1 1) Nothing
            viewPosition finished `shouldBe` Nothing


-- | 100 万円を貸し、1 回目（2027-02-28、利息 2,800 円と元本 250,000 円）に仕訳を対応付けた予定。
matching :: Day -> [(MatchStanding, [(SettlementPurpose, Integer)])] -> ScheduleView
matching today matches =
    view {
        viewReference = today
        , viewLines = deriveSchedule (const (Just True)) terms []
        , viewTerms = terms
        , viewMatches = Map.fromList [(Installment 1, map (uncurry matched) matches) | not (null matches)]
        }
    where
        view = oneYearLoan []
        terms =
            FinancingTerms {
                side = Lent
                , opening = AtInception (day 2027 1 31) (pos 1000000)
                , rates = (day 2027 1 31, 365 / 10000) :| []
                , repayment = LevelPrincipal (pos 250000)
                , dueDates = DueDateRule (day 2027 2 28) EndOfMonth 1 4 KeepDueDate
                , interest = InterestConvention (Daily Over365 ExcludeFirstDay CountToOriginalDate) InArrears Down
                }


matched :: MatchStanding -> [(SettlementPurpose, Integer)] -> MatchedEntry
matched standing parts =
    MatchedEntry
        ( Settlement
            (Installment 1)
            (mkId 500)
            (assured (nonEmpty [SettlementPart p 1 (pos n) | (p, n) <- parts]))
            AgreedInContract
        )
        (Just (day 2027 2 28))
        standing
        Nothing
