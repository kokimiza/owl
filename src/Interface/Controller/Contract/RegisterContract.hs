-- | コントローラー：契約の登録（FR-CTR-001）。入力欄を 'RegisterContractRequest' に詰め替える。
module Interface.Controller.Contract.RegisterContract
    ( RegisterContractField (..)
    , registerContractFields
    , registerContractUseCase
    )
where

import Data.Text (Text)
import Data.Time.Calendar (Day)

import Application.Command.Contract.RegisterContract (registerContract)
import Application.Port.Contract.RegisterContract
import Domain.Shared.Validation (toEither)
import Interface.Controller.Contract.ContractForm
import Interface.Controller.Form


data RegisterContractField
    = RegisterContractTitle
    | RegisterContractKind
    | RegisterContractCounterparty
    | RegisterContractStartsOn
    | RegisterContractEndsOn
    | RegisterContractRenewal
    | RegisterContractRenewalMonths
    | RegisterContractNoticeDays
    | RegisterContractAmount
    | RegisterContractCycleMonths
    | RegisterContractFirstPayment
    | RegisterContractNote
    deriving stock (Bounded, Enum, Eq, Ord, Show)


contractFields :: ContractFields RegisterContractField
contractFields =
    ContractFields
        RegisterContractTitle
        RegisterContractKind
        RegisterContractCounterparty
        RegisterContractStartsOn
        RegisterContractEndsOn
        RegisterContractRenewal
        RegisterContractRenewalMonths
        RegisterContractNoticeDays
        RegisterContractAmount
        RegisterContractCycleMonths
        RegisterContractFirstPayment
        RegisterContractNote


registerContractFields :: Day -> [(RegisterContractField, Text)]
registerContractFields = emptyContractFieldValues contractFields


registerContractUseCase
    :: Form RegisterContractField
    -> Either [FieldError RegisterContractField] (UseCase RegisterContractResponse)
registerContractUseCase form =
    (\r env s -> registerContract env s r)
        <$> toEither (RegisterContractRequest <$> contractContentOf contractFields form)
