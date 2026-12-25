-- | 繰上返済の記録（FR-SCH-005）。
module Application.Command.Contract.RecordPrepaymentSpec (spec) where

import Data.Text (Text)
import Data.Time.Calendar (fromGregorian)
import Test.Hspec

import Application.Command.Contract.AgreeTerms
import Application.Command.Contract.RecordPrepayment
import Application.Command.Contract.RegisterContract
import Application.Command.Env
import Application.Port.Contract.AgreeTerms
import Application.Port.Contract.RecordPrepayment
import Application.Port.Contract.RegisterContract
import Application.Port.Resolve.Error (RequestError (..))
import Application.Port.Resolve.Reference (resolveContract)
import Domain.Book (BookState, bookContracts)
import Domain.Contract
import Domain.Contract.Schedule
import Support.AppFixtures hiding (registered)
import Support.Fixtures (pos)
import Support.Loan


contractIn :: BookState -> Text -> Maybe Contract
contractIn s shown = either (const Nothing) (`findContract` bookContracts s) (resolveContract (bookContracts s) shown)


withLoan :: IO (BookState, Text)
withLoan = do
    s <- bookCreated
    registered <- expectCommitted (registerContract (envOn 2) s (RegisterContractRequest loanContent))
    pure (committedState registered, responseContract (committedResponse registered))


spec :: Spec
spec = describe "recordPrepayment" $
    it "DEC-045 keeps, for each prepayment, when its interest is paid" $ do
        (s, shown) <- withLoan
        agreed <- expectCommitted (agreeTerms (envOn 3) s (AgreeTermsRequest shown loanTerms))
        let
            prepay reduced whenPaid =
                recordPrepayment (envOn 4) (committedState agreed) $
                    RecordPrepaymentRequest shown (fromGregorian 2027 2 28) 300000 reduced whenPaid "資金に余裕"
            amendmentsOf result =
                fmap
                    (map recordedAmendment . agreedAmendments)
                    (contractIn (committedState result) shown >>= contractTerms)
        kept <- expectCommitted (prepay Nothing PayWithPrepayment)
        amendmentsOf kept
            `shouldBe` Just
                [PrincipalPrepaid (fromGregorian 2027 2 28) (Prepayment (pos 300000) KeepPayment PayWithPrepayment)]
        reducedTo <- expectCommitted (prepay (Just 150000) PayOnNextDue)
        amendmentsOf reducedTo
            `shouldBe` Just
                [ PrincipalPrepaid
                    (fromGregorian 2027 2 28)
                    (Prepayment (pos 300000) (ReducePayment (pos 150000)) PayOnNextDue)
                ]
        requestErrors (prepay (Just 0) PayOnNextDue) `shouldBe` [NonPositiveAmount 0]
