-- | 返済の条件の変更（FR-SCH-005）。
module Application.Command.Contract.AmendTermsSpec (spec) where

import Data.Text (Text)
import Data.Time.Calendar (fromGregorian)
import Test.Hspec

import Application.Command.Contract.AgreeTerms
import Application.Command.Contract.AmendTerms
import Application.Command.Contract.RegisterContract
import Application.Command.Env
import Application.Command.Error (AppError (..))
import Application.Port.Contract.AgreeTerms
import Application.Port.Contract.AmendTerms
import Application.Port.Contract.RegisterContract
import Application.Port.Contract.TermsInput
import Application.Port.Resolve.Error (RequestError (..))
import Application.Port.Resolve.Reference (resolveContract)
import Domain.Book (BookError (..), BookState, bookContracts)
import Domain.Contract
import Domain.Contract.Schedule
import Support.AppFixtures hiding (registered)
import Support.Loan


contractIn :: BookState -> Text -> Maybe Contract
contractIn s shown = either (const Nothing) (`findContract` bookContracts s) (resolveContract (bookContracts s) shown)


withLoan :: IO (BookState, Text)
withLoan = do
    s <- bookCreated
    registered <- expectCommitted (registerContract (envOn 2) s (RegisterContractRequest loanContent))
    pure (committedState registered, responseContract (committedResponse registered))


spec :: Spec
spec = describe "amendTerms" $
    it "FR-SCH-005 keeps the day and the reason of a change, and refuses one without a reason" $ do
        (s, shown) <- withLoan
        agreed <- expectCommitted (agreeTerms (envOn 3) s (AgreeTermsRequest shown loanTerms))
        let
            amend =
                amendTerms (envOn 4) (committedState agreed)
                    . AmendTermsRequest shown (fromGregorian 2027 3 1) (NewRate (1 / 100))
        amended <- expectCommitted (amend "利率の見直し")
        fmap
            (map recordedAmendment . agreedAmendments)
            (contractIn (committedState amended) shown >>= contractTerms)
            `shouldBe` Just [TermsAmended (fromGregorian 2027 3 1) (ChangeRate (1 / 100))]
        requestErrors (amend " ") `shouldBe` [EmptyReason "reason"]
        case amendTerms (envOn 3) s (AmendTermsRequest shown (fromGregorian 2027 3 1) (NewRate 0) "理由") of
            Left (Rejected [BookContractError (TermsNotAgreed _)]) -> pure ()
            other -> expectationFailure (either show (const "accepted") other)
