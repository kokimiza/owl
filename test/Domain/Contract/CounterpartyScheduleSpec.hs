-- | 相手方の返済予定表を契約上の予定にする範囲（設計書 6.34.4、PS9・FR-SCH-003・FR-SCH-005）。
module Domain.Contract.CounterpartyScheduleSpec (spec) where

import Data.Foldable (for_)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Time.Calendar (Day)
import Test.Hspec hiding (after, context)

import Domain.Contract
import Domain.Contract.CounterpartySchedule
import Domain.Contract.Schedule
import Domain.Evidence (EvidenceId)
import Domain.Shared.Money
import Support.Fixtures


-- | 100 万円を年 3.65%（1 日 100 円）で、月末ごとに 25 万円ずつ 4 回。
loan :: FinancingTerms
loan =
    FinancingTerms {
        side = Borrowed
        , opening = AtInception (day 2027 1 31) (pos 1000000)
        , rates = (day 2027 1 31, 365 / 10000) :| []
        , repayment = LevelPrincipal (pos 250000)
        , dueDates = DueDateRule (day 2027 2 28) EndOfMonth 1 4 KeepDueDate
        , interest = InterestConvention (Daily Over365 ExcludeFirstDay CountToOriginalDate) InArrears Down
        }


contract :: ContractId
contract = mkId 1


document, missing :: EvidenceId
document = mkId 21
missing = mkId 22


context :: ContractContext
context =
    ContractContext {
        counterpartyExists = const True
        , evidenceExists = (== document)
        , businessCalendar = const (Just True)
        , settlingJournal = const Nothing
        , statutoryOrder = const Nothing
        }


after :: [ContractCommand] -> Either [ContractError] ContractState
after = go start
    where
        go state = \case
            [] -> Right state
            c : rest -> decide context c state >>= \events -> go (foldl' applyEvent state events) rest
        start =
            foldl'
                applyEvent
                emptyContracts
                [ ContractRegistered
                    contract
                    (ContractInput "借入" LoanContract Nothing (day 2027 1 31) Nothing NoRenewal 0 Nothing Nothing)
                , ContractTermsAgreed contract loan
                ]


agreedAfter :: [ContractCommand] -> IO AgreedTerms
agreedAfter commands = do
    state <- expectRight "commands" (after commands)
    expectJust "agreed terms" (findContract contract state >>= contractTerms)


-- | 回の番号と利息。元本は 25 万円、期日は月末、残高の欄はない。
stating :: Day -> NonEmpty (Int, Integer) -> ContractCommand
stating madeOn rows = StateCounterpartySchedule contract (CounterpartySchedule madeOn document (row <$> rows))
    where
        row (n, charged) = StatedPayment n (dueOf n) (yen 250000) (yen charged) Nothing
        dueOf = \case
            1 -> day 2027 2 28
            2 -> day 2027 3 31
            3 -> day 2027 4 30
            _ -> day 2027 5 31


everyPayment :: Integer -> NonEmpty (Int, Integer)
everyPayment charged = (1, charged) :| [(n, charged) | n <- [2, 3, 4]]


raising :: Day -> ContractCommand
raising on = AmendTerms contract on (ChangeRate (73 / 1000)) why


prepaying :: Day -> ContractCommand
prepaying on = RecordPrepayment contract on (Prepayment (pos 100000) KeepPayment PayWithPrepayment) why


-- | 回ごとの、使っている予定表の番号（計算なら 'Nothing'）。
sources :: Maybe Day -> AgreedTerms -> IO [(LineKey, Maybe Int)]
sources asOf agreed = do
    planned <- expectRight "schedule" (agreedSchedule (const (Just True)) asOf agreed)
    pure [(lineKey l, replacedBy <$> computedFigure l) | l <- planned]


numbered :: [Maybe Int] -> [(LineKey, Maybe Int)]
numbered = zip (map Installment [1 ..])


refusals :: [ContractCommand] -> ContractCommand -> [ContractError]
refusals earlier command = either id (const []) (after (earlier <> [command]))


spec :: Spec
spec = describe "6.34.4 相手方の返済予定表" $ do
    it "FR-SCH-003 uses a schedule only for the payments it lists" $ do
        agreed <- agreedAfter [stating (day 2027 2 1) ((2, 1) :| [(3, 2)])]
        sources Nothing agreed `shouldReturn` numbered [Nothing, Just 1, Just 1, Nothing]
        paymentsAwaitingSchedule Nothing agreed `shouldBe` []
    it
        "FR-SCH-003 replaces only the listed payments, and goes back when withdrawn"
        $ do
            let
                both = [stating (day 2027 2 1) (everyPayment 1), stating (day 2027 3 1) ((3, 9) :| [])]
            replacedOnce <- agreedAfter both
            sources Nothing replacedOnce `shouldReturn` numbered [Just 1, Just 1, Just 2, Just 1]
            returned <- agreedAfter (both <> [WithdrawCounterpartySchedule contract 2 why])
            sources Nothing returned `shouldReturn` numbered (replicate 4 (Just 1))
            map withdrawnFor (counterpartySchedules returned) `shouldBe` [Nothing, Just why]
            -- 取り消した番号は使い回さない
            nextScheduleNumber returned `shouldBe` 3
    it
        "PS3 FR-SCH-005 a change of terms affects the payment due on its first day, and not the one before"
        $ for_
            [ (day 2027 4 1, [Just 1, Just 1, Nothing, Nothing], [3, 4])
            , (day 2027 4 30, [Just 1, Just 1, Nothing, Nothing], [3, 4])
            , (day 2027 5 1, [Just 1, Just 1, Just 1, Nothing], [4])
            ]
            \(on, expected, awaiting) -> do
                agreed <- agreedAfter [stating (day 2027 2 1) (everyPayment 1), raising on]
                found <- sources Nothing agreed
                (on, found) `shouldBe` (on, numbered expected)
                (on, paymentsAwaitingSchedule Nothing agreed) `shouldBe` (on, awaiting)
    it "PS3 FR-SCH-005 a prepayment on a due date leaves the payment of that day as it was" $ do
        agreed <- agreedAfter [stating (day 2027 2 1) (everyPayment 1), prepaying (day 2027 3 31)]
        found <- sources Nothing agreed
        [source | (Installment 2, source) <- found] `shouldBe` [Just 1]
        [source | (Installment 3, source) <- found] `shouldBe` [Nothing]
        paymentsAwaitingSchedule Nothing agreed `shouldBe` [3, 4]
    it "FR-SCH-005 a schedule recorded after the change already takes it into account" $ do
        agreed <- agreedAfter [raising (day 2027 4 1), stating (day 2027 4 1) (everyPayment 1)]
        sources Nothing agreed `shouldReturn` numbered (replicate 4 (Just 1))
        paymentsAwaitingSchedule Nothing agreed `shouldBe` []
    it "PS3 as of a day before the change, the earlier schedule still applies" $ do
        agreed <- agreedAfter [stating (day 2027 2 1) (everyPayment 1), raising (day 2027 4 1)]
        sources (Just (day 2027 3 31)) agreed `shouldReturn` numbered (replicate 4 (Just 1))
        paymentsAwaitingSchedule (Just (day 2027 3 31)) agreed `shouldBe` []
        sources (Just (day 2027 4 1)) agreed `shouldReturn` numbered [Just 1, Just 1, Nothing, Nothing]
        sources (Just (day 2027 1 31)) agreed `shouldReturn` numbered (replicate 4 Nothing)
    it "PS9 keeps the calculated figures beside the counterparty's" $ do
        agreed <- agreedAfter [stating (day 2027 2 1) (everyPayment 1)]
        plain <- agreedAfter []
        planned <- expectRight "schedule" (agreedSchedule (const (Just True)) Nothing agreed)
        calculated <- expectRight "schedule" (agreedSchedule (const (Just True)) Nothing plain)
        [(dueOn l, principal l, interestAmount l, remaining l) | l <- calculated]
            `shouldBe` [ (computedDueOn c, computedPrincipal c, computedInterest c, computedRemaining c)
                       | l <- planned
                       , Just c <- [computedFigure l]
                       ]
        map interestAmount planned `shouldBe` replicate 4 (yen 1)
    it "FR-SCH-003 refuses a schedule without its document, and one that does not fit" $ do
        let
            withDocument evidence rows =
                StateCounterpartySchedule contract (CounterpartySchedule (day 2027 2 1) evidence rows)
            payment n on charged = StatedPayment n on (yen 250000) (yen charged) (Just (yen 0))
        refusals [] (withDocument missing (payment 1 (day 2027 2 28) 1 :| []))
            `shouldBe` [ContractEvidenceNotFound missing]
        refusals
            []
            (withDocument document (payment 1 (day 2027 2 28) (-1) :| [payment 9 (day 2027 2 28) 1]))
            `shouldBe` map
                CounterpartyScheduleRejected
                [StatedAmountNegative 1, StatedOutOfOrder 9, StatedOutsidePlan 9]
    it "FR-SCH-003 refuses to withdraw a schedule that is not there, or twice" $ do
        let
            withdrawing n = WithdrawCounterpartySchedule contract n why
            stated = stating (day 2027 2 1) (everyPayment 1)
        refusals [] (withdrawing 1) `shouldBe` [CounterpartyScheduleRejected (NoSuchCounterpartySchedule 1)]
        refusals [stated, withdrawing 1] (withdrawing 1)
            `shouldBe` [CounterpartyScheduleRejected (CounterpartyScheduleAlreadyWithdrawn 1)]
