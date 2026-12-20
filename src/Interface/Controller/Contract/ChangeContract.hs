-- | コントローラー：契約の変更（FR-CTR-002）。入力欄を 'ChangeContractRequest' に詰め替える。
module Interface.Controller.Contract.ChangeContract
    ( ChangeContractField (..)
    , changeContractFields
    , changeContractUseCase
    )
where

import Data.Text (Text)

import Application.Command.Contract.ChangeContract (changeContract)
import Application.Port.Contract.ChangeContract
import Domain.Contract (ContractInput)
import Domain.Shared.Validation (toEither)
import Interface.Controller.Contract.ContractForm
import Interface.Controller.Form


data ChangeContractField
    = ChangeContractContract
    | ChangeContractTitle
    | ChangeContractKind
    | ChangeContractCounterparty
    | ChangeContractStartsOn
    | ChangeContractEndsOn
    | ChangeContractRenewal
    | ChangeContractRenewalMonths
    | ChangeContractNoticeDays
    | ChangeContractAmount
    | ChangeContractCycleMonths
    | ChangeContractFirstPayment
    | ChangeContractNote
    | ChangeContractReason
    deriving stock (Bounded, Enum, Eq, Ord, Show)


contractFields :: ContractFields ChangeContractField
contractFields =
    ContractFields
        ChangeContractTitle
        ChangeContractKind
        ChangeContractCounterparty
        ChangeContractStartsOn
        ChangeContractEndsOn
        ChangeContractRenewal
        ChangeContractRenewalMonths
        ChangeContractNoticeDays
        ChangeContractAmount
        ChangeContractCycleMonths
        ChangeContractFirstPayment
        ChangeContractNote


-- | 入力欄と初期値（選んだ契約の今の内容。取引先は表示形式で渡す）。
changeContractFields :: Text -> Maybe Text -> ContractInput -> [(ChangeContractField, Text)]
changeContractFields ref counterparty content =
    (ChangeContractContract, ref)
        : contractFieldValues contractFields counterparty content
            <> [(ChangeContractReason, mempty)]


changeContractUseCase
    :: Form ChangeContractField
    -> Either [FieldError ChangeContractField] (UseCase ChangeContractResponse)
changeContractUseCase form =
    (\r env s -> changeContract env s r)
        <$> toEither
            ( ChangeContractRequest
                <$> text form ChangeContractContract
                <*> contractContentOf contractFields form
                <*> text form ChangeContractReason
            )
