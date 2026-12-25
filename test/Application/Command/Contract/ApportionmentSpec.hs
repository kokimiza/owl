-- | 期間配分の登録・途中の解約・取消（FR-SCH-008、設計書 6.34.2）。
module Application.Command.Contract.ApportionmentSpec (spec) where

import Data.Text (Text)
import Test.Hspec

import Application.Command.Contract.ApportionAmount
import Application.Command.Contract.EndApportionment
import Application.Command.Contract.RegisterContract
import Application.Command.Contract.RetractApportionment
import Application.Command.Contract.TerminateContract
import Application.Command.Env
import Application.Port.Contract.ApportionAmount
import Application.Port.Contract.EndApportionment
import Application.Port.Contract.RegisterContract
import Application.Port.Contract.RetractApportionment
import Application.Port.Contract.TerminateContract
import Application.Port.Resolve.Error (RequestError (..))
import Application.Port.Resolve.Reference (resolveContract)
import Domain.Book (BookState, bookContracts, bookLedger)
import Domain.Contract
import Domain.Contract.Apportionment hiding (endApportionment, retractApportionment)
import Domain.Shared.Money (RoundingMethod (..))
import Support.AppFixtures hiding (registered)
import Support.Fixtures
import Support.Loan (loanContent)


withContract :: IO (BookState, Text)
withContract = do
    s <- bookCreated
    registered <- expectCommitted (registerContract (envOn 2) s (RegisterContractRequest loanContent))
    pure (committedState registered, responseContract (committedResponse registered))


premium :: Text -> ApportionAmountRequest
premium shown =
    ApportionAmountRequest
        shown
        PaidInAdvance
        120000
        (day 2027 4 1)
        (day 2028 3 31)
        ByCalendarMonth
        Down


recordsIn :: BookState -> Text -> IO [Apportionment]
recordsIn s shown = do
    i <- expectResolved (resolveContract (bookContracts s) shown)
    contractApportionments <$> expectJust "the contract" (findContract i (bookContracts s))


spec :: Spec
spec = describe "apportionment use cases" $ do
    it "FR-SCH-008 records only the terms, one number for each year's premium, and no journal entry" $ do
        (s, shown) <- withContract
        first' <- expectCommitted (apportionAmount (envOn 3) s (premium shown))
        second' <-
            expectCommitted $
                apportionAmount
                    (envOn 4)
                    (committedState first')
                    (premium shown) {aaFrom = day 2028 4 1, aaTo = day 2029 3 31}
        ( responseApportionment (committedResponse first')
            , responseApportionment (committedResponse second')
            )
            `shouldBe` (1, 2)
        records <- recordsIn (committedState second') shown
        map apportionmentNumber records `shouldBe` [1, 2]
        map apportionmentStatus records `shouldBe` [Apportioning, Apportioning]
        bookLedger (committedState second') `shouldBe` bookLedger s
    it "FR-SCH-008 keeps the refund and the reason, and leaves the other records alone" $ do
        (s, shown) <- withContract
        one <- expectCommitted (apportionAmount (envOn 3) s (premium shown))
        two <- expectCommitted (apportionAmount (envOn 4) (committedState one) (premium shown))
        ended <-
            expectCommitted $
                endApportionment
                    (envOn 5)
                    (committedState two)
                    (EndApportionmentRequest shown 2 (day 2027 10 1) 45000 "解約")
        records <- recordsIn (committedState ended) shown
        map apportionmentStatus records
            `shouldBe` [Apportioning, EndedEarly (day 2027 10 1) (yen 45000) (reason "解約")]
        retracted <-
            expectCommitted $
                retractApportionment (envOn 6) (committedState ended) (RetractApportionmentRequest shown 2 "契約が違った")
        after' <- recordsIn (committedState retracted) shown
        map apportionmentStatus after' `shouldBe` [Apportioning, ApportionmentRetracted (reason "契約が違った")]
        -- 取り消した番号は使い回さない
        three <- expectCommitted (apportionAmount (envOn 7) (committedState retracted) (premium shown))
        responseApportionment (committedResponse three) `shouldBe` 3
    it "FR-SCH-008 refuses what the domain refuses, and records nothing" $ do
        (s, shown) <- withContract
        apportionAmount (envOn 3) s (premium shown) {aaTo = day 2028 3 30} `shouldSatisfy` isRejected
        endApportionment (envOn 3) s (EndApportionmentRequest shown 1 (day 2027 10 1) 0 "解約")
            `shouldSatisfy` isRejected
        retractApportionment (envOn 3) s (RetractApportionmentRequest shown 1 "誤り")
            `shouldSatisfy` isRejected
        requestErrors (apportionAmount (envOn 3) s (premium shown) {aaTotal = 0, aaTo = day 2027 3 31})
            `shouldBe` [NonPositiveAmount 0, InvalidDateRange (day 2027 4 1) (day 2027 3 31)]
    it "FR-SCH-008 refuses a period that starts once the contract is over, but not one from before" $ do
        (s, shown) <- withContract
        over <-
            expectCommitted (terminateContract (envOn 3) s (TerminateContractRequest shown (day 2027 6 1) "解約"))
        let
            from start = apportionAmount (envOn 4) (committedState over) (premium shown) {aaFrom = start, aaBasis = ByDay}
        from (day 2027 6 1) `shouldSatisfy` isRejected
        from (day 2027 5 31) `shouldSatisfy` (not . isRejected)
