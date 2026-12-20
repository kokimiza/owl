-- | 契約書の証憑の紐付け（FR-CTR-004）。
module Application.Command.Contract.LinkContractEvidenceSpec (spec) where

import Data.Time.Calendar (fromGregorian)
import Test.Hspec

import Application.Command.Contract.LinkContractEvidence
import Application.Command.Contract.RegisterContract
import Application.Command.Env
import Application.Port.Contract.Input (ContractContentInput (..))
import Application.Port.Contract.LinkContractEvidence
import Application.Port.Contract.RegisterContract
import Application.Port.Resolve.Reference (resolveContract)
import Domain.Book (bookContracts)
import Domain.Contract
    ( ContractKind (..)
    , RenewalTerms (..)
    , contractEvidence
    , findContract
    )
import Support.AppFixtures hiding (registered)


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
        , cciPayment = Nothing
        , cciNote = Nothing
        }


spec :: Spec
spec = describe "linkContractEvidence" $ do
    it "FR-CTR-004 rejects an unknown evidence id without touching the contract" $ do
        s <- bookCreated
        registered <-
            expectCommitted (registerContract (envOn 2) s (RegisterContractRequest lease))
        let
            shown = responseContract (committedResponse registered)
        linkContractEvidence
            (envOn 3)
            (committedState registered)
            (LinkContractEvidenceRequest shown "EVD-000000" "契約書を紐付け")
            `shouldSatisfy` (not . null . requestErrors)
        let
            contracts = bookContracts (committedState registered)
            found =
                either (const Nothing) (`findContract` contracts) (resolveContract contracts shown)
        fmap contractEvidence found `shouldBe` Just []
    it "FR-CTR-004 rejects a blank reason" $ do
        s <- bookCreated
        registered <-
            expectCommitted (registerContract (envOn 2) s (RegisterContractRequest lease))
        linkContractEvidence
            (envOn 3)
            (committedState registered)
            (LinkContractEvidenceRequest (responseContract (committedResponse registered)) "EVD-000000" " ")
            `shouldSatisfy` (not . null . requestErrors)
