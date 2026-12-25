-- | 回の進み具合と、予定表から読み取る残り（設計書 6.34.3, FR-SCH-006）。
module Domain.Contract.ProgressSpec (spec) where

import Data.List.NonEmpty (NonEmpty (..))
import Test.Hspec

import Data.Map.Strict qualified as Map

import Domain.Book.Account (Side (..))
import Domain.Contract.Progress
import Domain.Contract.Schedule
import Domain.Contract.Settlement
import Domain.Shared.Money
import Support.Fixtures


-- | 100 万円を年 3.65%（1 日 100 円）で、月末ごとに 4 回。1 回目は利息 2,800 円と元本 250,000 円。
loan :: FinancingTerms
loan =
    FinancingTerms {
        side = Lent
        , opening = AtInception (day 2027 1 31) (pos 1000000)
        , rates = (day 2027 1 31, 365 / 10000) :| []
        , repayment = LevelPrincipal (pos 250000)
        , dueDates = DueDateRule (day 2027 2 28) EndOfMonth 1 4 KeepDueDate
        , interest = InterestConvention (Daily Over365 ExcludeFirstDay CountToOriginalDate) InArrears Down
        }


planned :: FinancingTerms -> IO [PlannedLine]
planned terms = expectRight "a schedule" (deriveSchedule (const (Just True)) terms [])


-- | 仕訳の 2 番目の明細を、1 回目の元本に充てた対応付け。
matched :: Integer -> Settlement
matched amount =
    Settlement
        (Installment 1)
        (mkId 500)
        (SettlementPart Principal 2 (pos amount) :| [])
        AgreedInContract


journal :: JournalStanding -> SettlingJournal
journal standing =
    SettlingJournal
        standing
        (day 2027 2 28)
        (Map.fromList [(1, (Debit, pos 1000)), (2, (Credit, pos 1000))])


spec :: Spec
spec = do
    describe "deriveMatchStanding" $ do
        it
            "FR-SCH-006 counts a posted entry, waits for a draft, and lapses with a cancelled or discarded one"
            $ do
                let
                    standingOf found = deriveMatchStanding Lent found (matched 1000)
                map
                    standingOf
                    [Just (journal StandsPosted), Just (journal StandsAsDraft), Just (journal StandsCancelled), Nothing]
                    `shouldBe` [MatchCounts, MatchAwaitsPosting, MatchLapsed, MatchLapsed]
        it "does not count an entry whose line is smaller than the amount, or on the other side" $ do
            deriveMatchStanding Lent (Just (journal StandsPosted)) (matched 1001) `shouldBe` MatchUnsupported
            deriveMatchStanding Lent (Just (journal StandsAsDraft)) (matched 1001) `shouldBe` MatchUnsupported
            deriveMatchStanding Borrowed (Just (journal StandsPosted)) (matched 1000)
                `shouldBe` MatchUnsupported
            -- 取り消した仕訳は、明細を問わず数えない
            deriveMatchStanding Lent (Just (journal StandsCancelled)) (matched 1001) `shouldBe` MatchLapsed
        it "PS5 a draft holds the payment, a lapsed or unsupported entry does not" $
            map ownsPayment [MatchCounts, MatchAwaitsPosting, MatchLapsed, MatchUnsupported]
                `shouldBe` [True, True, False, False]
    describe "derivePaymentStatus" $ do
        it "does not take a payment of nothing for a paid one until an entry is posted" $ do
            lines' <- planned loan
            line <- expectJust "a payment" (lookup (Installment 1) [(lineKey l, l) | l <- lines'])
            let
                nothing = line {principal = yen 0, interestAmount = yen 0}
            derivePaymentStatus (day 2027 2 1) nothing [] `shouldBe` Planned
            derivePaymentStatus (day 2027 2 1) nothing [(MatchCounts, matched 1)] `shouldBe` Paid
    describe "outlook" $ do
        it "the balance starts on the day of the loan" $ do
            lines' <- planned loan
            map
                (\d -> deriveBalanceOn d loan lines')
                [day 2027 1 30, day 2027 1 31, day 2027 2 28, day 2027 3 1]
                `shouldBe` [Nothing, Just (yen 1000000), Just (yen 1000000), Just (yen 750000)]
        it "counts the principal due on the day itself as still due" $ do
            lines' <- planned loan
            derivePrincipalDue (day 2027 2 28) loan lines' `shouldBe` (yen 1000000, yen 0)
            derivePrincipalDue (day 2027 3 1) loan lines' `shouldBe` (yen 750000, yen 0)
        it "warns of a last payment only when it is more than twice the one before" $ do
            lines' <- planned loan
            let
                -- 最終回の前の回の支払額を 1,000 円、最終回を n 円にする
                ending n =
                    [ l {principal = yen (if lineKey l == Installment 4 then n else 1000), interestAmount = yen 0}
                    | l <- lines'
                    ]
                warned = maybe False (const True) . findLargerFinalPayment loan [] . ending
            map warned [1000, 2000, 2001] `shouldBe` [False, False, True]
    describe "differsFromComputed" $
        it "PS9 finds a stated payment that differs in its amounts or only in its day" $ do
            lines' <- planned loan
            line <- expectJust "a payment" (lookup (Installment 1) [(lineKey l, l) | l <- lines'])
            let
                same = ComputedFigure 1 (dueOn line) (principal line) (interestAmount line) (remaining line)
                differs computed = maybe False (const True) (differsFromComputed line {computedFigure = computed})
            map
                differs
                [ Nothing
                , Just same
                , Just same {computedDueOn = day 2027 3 1}
                , Just same {computedPrincipal = yen 1}
                , Just same {computedInterest = yen 1}
                , Just same {computedRemaining = yen 1}
                ]
                `shouldBe` [False, False, True, True, True, True]
