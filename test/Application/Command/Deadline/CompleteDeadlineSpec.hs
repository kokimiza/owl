-- | 期限の完了記録（FR-DLN-005）。
module Application.Command.Deadline.CompleteDeadlineSpec (spec) where

import Data.Time.Calendar (fromGregorian)
import Test.Hspec

import Application.Command.Contract.RegisterContract
import Application.Command.Deadline.CompleteDeadline
import Application.Command.Deadline.ReopenDeadline
import Application.Command.Env
import Application.Port.Contract.Input (ContractContentInput (..))
import Application.Port.Contract.RegisterContract
import Application.Port.Deadline.CompleteDeadline
import Application.Port.Deadline.ReopenDeadline
import Application.Port.Resolve.Reference (displayDeadlineKey, resolveContract)
import Domain.Book (bookContracts, bookDeadlines)
import Domain.Contract
    ( BillingCycle (..)
    , ContractKind (..)
    , PaymentTerms (..)
    , RenewalTerms (..)
    )
import Domain.Deadline (DeadlineCategory (..), DeadlineKey (..), findCompletion)
import Domain.Shared.Money (Currency (..), Money (..))
import Support.AppFixtures hiding (registered)


subscription :: ContractContentInput
subscription =
    ContractContentInput {
        cciTitle = "クラウド利用料"
        , cciKind = SubscriptionContract
        , cciCounterparty = Nothing
        , cciStartsOn = fromGregorian 2026 4 1
        , cciEndsOn = Nothing
        , cciRenewal = ManualRenewal
        , cciNoticeDays = 30
        , cciPayment =
            Just (PaymentTerms (Money JPY 3000) (BillingCycle 1) (fromGregorian 2026 4 15))
        , cciNote = Nothing
        }


spec :: Spec
spec = describe "completeDeadline" $ do
    it "FR-DLN-005 records completion of a derived contract payment and can reopen it" $ do
        s <- bookCreated
        registered <-
            expectCommitted (registerContract (envOn 2) s (RegisterContractRequest subscription))
        let
            state = committedState registered
            contract =
                either
                    (error "contract id")
                    id
                    ( resolveContract
                        (bookContracts state)
                        (responseContract (committedResponse registered))
                    )
            key = ContractDeadlineKey contract ContractPayment (fromGregorian 2026 4 15)
            shown = displayDeadlineKey state key
        completed <-
            expectCommitted
                ( completeDeadline
                    (envOn 3)
                    state
                    (CompleteDeadlineRequest shown (fromGregorian 2026 4 14) (Just "口座振替"))
                )
        findCompletion key (bookDeadlines (committedState completed))
            `shouldSatisfy` maybe False (const True)
        reopened <-
            expectCommitted
                ( reopenDeadline
                    (envOn 4)
                    (committedState completed)
                    (ReopenDeadlineRequest shown "完了日を取り違えた")
                )
        findCompletion key (bookDeadlines (committedState reopened)) `shouldBe` Nothing
    it "FR-DLN-005 records completion of a deadline far in the future (no fixed search window)" $ do
        s <- bookCreated
        registered <-
            expectCommitted
                ( registerContract
                    (envOn 2)
                    s
                    ( RegisterContractRequest
                        subscription {
                            cciStartsOn = fromGregorian 2101 1 1
                            , cciPayment = Just (PaymentTerms (Money JPY 3000) (BillingCycle 12) (fromGregorian 2101 1 15))
                            }
                    )
                )
        let
            state = committedState registered
        contract <-
            expectResolved
                (resolveContract (bookContracts state) (responseContract (committedResponse registered)))
        let
            key = ContractDeadlineKey contract ContractPayment (fromGregorian 2101 1 15)
        completed <-
            expectCommitted
                ( completeDeadline
                    (envOn 3)
                    state
                    (CompleteDeadlineRequest (displayDeadlineKey state key) (fromGregorian 2101 1 14) Nothing)
                )
        findCompletion key (bookDeadlines (committedState completed))
            `shouldSatisfy` maybe False (const True)
    it "FR-DLN-005 rejects a deadline that is not derived" $ do
        s <- bookCreated
        completeDeadline
            (envOn 2)
            s
            (CompleteDeadlineRequest "income-tax.filing@TP2026" (fromGregorian 2027 3 1) Nothing)
            `shouldSatisfy` (not . null . requestErrors)
