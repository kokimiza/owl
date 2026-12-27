-- | 同じ契約の二重の登録かもしれない契約の点検（設計書 7 章 CHK-CTR-01）。
module Domain.Book.LookAlikeContractSpec (spec) where

import Test.Hspec

import Domain.Book
import Domain.Contract
    ( ContractCommand (..)
    , ContractId
    , ContractInput (..)
    , ContractKind (..)
    , RenewalTerms (..)
    )
import Domain.Master.Counterparty (CounterpartyCommand (..), CounterpartyId, namedCounterparty)
import Domain.Shared.Check
import Domain.Shared.Ref (EntityRef (..))
import Support.Fixtures
import Support.RecordedBook


landlord, insurer :: CounterpartyId
landlord = mkId 961
insurer = mkId 962


contract :: Int -> ContractId
contract n = mkId (970 + n)


lease :: ContractInput
lease =
    ContractInput {
        contractTitle = "事務所の賃貸借"
        , contractKind = LeaseContract
        , contractCounterparty = Just landlord
        , contractStartsOn = day 2027 4 1
        , contractEndsOn = Nothing
        , contractRenewal = NoRenewal
        , contractNoticeDays = 0
        , contractPayment = Nothing
        , contractNote = Nothing
        }


registering :: Int -> ContractInput -> BookCommand
registering n = WriteContract . RegisterContract (contract n)


listed :: [BookCommand] -> IO [(CheckStatus, [[Int]])]
listed commands = do
    state <- recorded (const (parties <> commands))
    pure
        [ ( checkStatus c
          , [[n | n <- [1 .. 4], RefContract (contract n) `elem` refs] | Finding refs <- checkFindings c]
          )
        | c <- checkBook emptyCheckInputs state
        , checkId c == "CHK-CTR-01"
        ]
    where
        parties =
            [ WriteCounterparty (RegisterCounterparty landlord (namedCounterparty "大家"))
            , WriteCounterparty (RegisterCounterparty insurer (namedCounterparty "保険会社"))
            ]


spec :: Spec
spec = describe "CHK-CTR-01 FR-CTR-001 二重の登録かもしれない契約" do
    it
        "lists two contracts of the same kind with the same party from the same day, whatever their titles"
        $ listed [registering 1 lease, registering 2 lease {contractTitle = "オフィス"}]
            `shouldReturn` [(Info, [[1, 2]])]
    it "does not list contracts that differ in party, kind or start" $
        listed
            [ registering 1 lease
            , registering 2 lease {contractCounterparty = Just insurer}
            , registering 3 lease {contractKind = InsuranceContract}
            , registering 4 lease {contractStartsOn = day 2027 4 2}
            ]
            `shouldReturn` [(Passed, [])]
    it "does not guess about contracts without a party" $
        listed
            [ registering 1 lease {contractCounterparty = Nothing}
            , registering 2 lease {contractCounterparty = Nothing}
            ]
            `shouldReturn` [(Passed, [])]
    it "disappears once one of them is terminated on the day it started" $
        listed
            [ registering 1 lease
            , registering 2 lease
            , WriteContract (TerminateContract (contract 2) (day 2027 4 1) why)
            ]
            `shouldReturn` [(Passed, [])]
    it "does not apply to a book without contracts" $
        listed [] `shouldReturn` [(NotApplicable, [])]
