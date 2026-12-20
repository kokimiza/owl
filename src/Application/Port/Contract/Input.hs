{- | 契約の内容の入口向け入力（FR-CTR-001）。

取引先は短縮 ID の文字列で受け、Application が解決する。
ドメインの 'Domain.Contract.ContractInput' を入口に漏らさない。
-}
module Application.Port.Contract.Input
    ( ContractContentInput (..)
    , resolveContractContent
    )
where

import Data.Text (Text)
import Data.Time.Calendar (Day)

import Application.Port.Resolve.Error (Resolving, resolved)
import Application.Port.Resolve.Reference (resolveCounterparty)
import Domain.Book.State (BookState, bookCounterparties)
import Domain.Contract
    ( BillingCycle
    , ContractInput (..)
    , ContractKind
    , PaymentTerms
    , RenewalTerms
    )


data ContractContentInput = ContractContentInput {
    cciTitle :: Text
    , cciKind :: ContractKind
    , cciCounterparty :: Maybe Text
    , cciStartsOn :: Day
    , cciEndsOn :: Maybe Day
    , cciRenewal :: RenewalTerms
    , cciNoticeDays :: Int
    , cciPayment :: Maybe PaymentTerms
    , cciNote :: Maybe Text
    }
    deriving stock (Eq, Show)


resolveContractContent :: BookState -> ContractContentInput -> Resolving ContractInput
resolveContractContent state input =
    (\counterparty -> base {contractCounterparty = counterparty})
        <$> traverse (resolved . resolveCounterparty (bookCounterparties state)) (cciCounterparty input)
    where
        base =
            ContractInput {
                contractTitle = cciTitle input
                , contractKind = cciKind input
                , contractCounterparty = Nothing
                , contractStartsOn = cciStartsOn input
                , contractEndsOn = cciEndsOn input
                , contractRenewal = cciRenewal input
                , contractNoticeDays = cciNoticeDays input
                , contractPayment = cciPayment input
                , contractNote = cciNote input
                }
