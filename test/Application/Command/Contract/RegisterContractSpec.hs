-- | 契約の登録（FR-CTR-001）。
module Application.Command.Contract.RegisterContractSpec (spec) where

import Data.Time.Calendar (fromGregorian)
import Test.Hspec

import Application.Command.Contract.RegisterContract
import Application.Command.Env
import Application.Port.Contract.Input (ContractContentInput (..))
import Application.Port.Contract.RegisterContract
import Application.Port.Resolve.Reference (resolveContract)
import Domain.Book (bookContracts)
import Domain.Contract
    ( BillingCycle (..)
    , ContractKind (..)
    , PaymentTerms (..)
    , RenewalTerms (..)
    , contractContent
    , contractTitle
    , findContract
    )
import Domain.Shared.Money (Currency (..), Money (..))
import Support.AppFixtures


lease :: ContractContentInput
lease =
    ContractContentInput {
        cciTitle = "事務所の賃貸借"
        , cciKind = LeaseContract
        , cciCounterparty = Nothing
        , cciStartsOn = fromGregorian 2026 4 1
        , cciEndsOn = Just (fromGregorian 2028 3 31)
        , cciRenewal = AutoRenewal 24
        , cciNoticeDays = 90
        , cciPayment =
            Just (PaymentTerms (Money JPY 120000) (BillingCycle 1) (fromGregorian 2026 4 30))
        , cciNote = Nothing
        }


spec :: Spec
spec = describe "registerContract" $ do
    it "FR-CTR-001 registers a contract and responds with a resolvable id" $ do
        s <- bookCreated
        c <- expectCommitted (registerContract (envOn 2) s (RegisterContractRequest lease))
        let
            contracts = bookContracts (committedState c)
            found =
                either
                    (const Nothing)
                    (`findContract` contracts)
                    (resolveContract contracts (responseContract (committedResponse c)))
        fmap (contractTitle . contractContent) found `shouldBe` Just "事務所の賃貸借"
    it "CT1 rejects a blank title through the domain" $ do
        s <- bookCreated
        registerContract (envOn 2) s (RegisterContractRequest lease {cciTitle = " "})
            `shouldSatisfy` isRejected
