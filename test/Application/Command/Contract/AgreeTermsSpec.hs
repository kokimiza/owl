-- | 返済の条件の登録（FR-SCH-001）。
module Application.Command.Contract.AgreeTermsSpec (spec) where

import Data.Text (Text)
import Data.Time.Calendar (fromGregorian)
import Test.Hspec

import Application.Command.Contract.AgreeTerms
import Application.Command.Contract.RegisterContract
import Application.Command.Env
import Application.Command.Error (AppError (..))
import Application.Port.Contract.AgreeTerms
import Application.Port.Contract.Input (ContractContentInput (..))
import Application.Port.Contract.RegisterContract
import Application.Port.Contract.TermsInput
import Application.Port.Resolve.Error (RequestError (..))
import Application.Port.Resolve.Reference (displayContractIn, resolveContract)
import Domain.Book (BookError (..), BookState, bookContracts)
import Domain.Contract
import Domain.Contract.Schedule
import Support.AppFixtures hiding (registered)
import Support.Fixtures (expectRight, pos)
import Support.Loan


contractIn :: BookState -> Text -> Maybe Contract
contractIn s shown = either (const Nothing) (`findContract` bookContracts s) (resolveContract (bookContracts s) shown)


withLoan :: IO (BookState, Text)
withLoan = do
    s <- bookCreated
    registered <- expectCommitted (registerContract (envOn 2) s (RegisterContractRequest loanContent))
    pure (committedState registered, responseContract (committedResponse registered))


spec :: Spec
spec = describe "agreeTerms" $ do
    it "FR-SCH-001 records the terms, with the interest convention, as part of the contract" $ do
        (s, shown) <- withLoan
        agreed <- expectCommitted (agreeTerms (envOn 3) s (AgreeTermsRequest shown loanTerms))
        let
            recorded = contractIn (committedState agreed) shown >>= contractTerms
        fmap (interest . agreedTerms) recorded `shouldBe` Just statedConvention
        fmap (opening . agreedTerms) recorded
            `shouldBe` Just (AtInception (fromGregorian 2027 1 31) (pos 1000000))
        fmap agreedAmendments recorded `shouldBe` Just []
    it "FR-SCH-004 marks a loan carried in part-way" $ do
        (s, shown) <- withLoan
        agreed <-
            expectCommitted (agreeTerms (envOn 3) s (AgreeTermsRequest shown loanTerms {tiCarriedIn = True}))
        fmap (opening . agreedTerms) (contractIn (committedState agreed) shown >>= contractTerms)
            `shouldBe` Just (CarriedIn (fromGregorian 2027 1 31) (pos 1000000))
    it "DEC-045 copies the convention only from a contract with the same counterparty" $ do
        (s, shown) <- withLoan
        agreed <- expectCommitted (agreeTerms (envOn 3) s (AgreeTermsRequest shown loanTerms))
        second <-
            expectCommitted
                ( registerContract
                    (envOn 4)
                    (committedState agreed)
                    (RegisterContractRequest loanContent {cciTitle = "二本目"})
                )
        -- 契約が増えると前の短縮 ID では一つに決まらないので、増えた後の帳簿の表示で指定する
        first <-
            expectRight "the first contract" (resolveContract (bookContracts (committedState agreed)) shown)
        let
            source = displayContractIn (bookContracts (committedState second)) first
            copied =
                AgreeTermsRequest
                    (responseContract (committedResponse second))
                    loanTerms {tiConvention = CopiedConvention source}
        -- どちらの契約にも取引先がないので、同じ取引先とはいえない
        case agreeTerms (envOn 5) (committedState second) copied of
            Left (Rejected [BookContractError (ConventionFromAnotherCounterparty _)]) -> pure ()
            other -> expectationFailure (either show (const "accepted") other)
    it "rejects amounts that are not pos and unknown contracts" $ do
        (s, shown) <- withLoan
        requestErrors
            ( agreeTerms
                (envOn 3)
                s
                (AgreeTermsRequest shown loanTerms {tiPrincipal = 0, tiRepayment = LevelPaymentOf (-1)})
            )
            `shouldBe` [NonPositiveAmount 0, NonPositiveAmount (-1)]
        requestErrors (agreeTerms (envOn 3) s (AgreeTermsRequest "nope" loanTerms))
            `shouldSatisfy` (not . null)
