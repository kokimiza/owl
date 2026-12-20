-- | コントローラー：契約の解約（FR-CTR-002）。入力欄を 'TerminateContractRequest' に詰め替える。
module Interface.Controller.Contract.TerminateContract
    ( TerminateContractField (..)
    , terminateContractFields
    , terminateContractUseCase
    )
where

import Data.Text (Text)
import Data.Time.Calendar (Day)

import Application.Command.Contract.TerminateContract (terminateContract)
import Application.Port.Contract.TerminateContract
import Domain.Shared.Validation (toEither)
import Interface.Controller.Form


data TerminateContractField
    = TerminateContractContract
    | TerminateContractTerminatedOn
    | TerminateContractReason
    deriving stock (Bounded, Enum, Eq, Ord, Show)


terminateContractFields :: Text -> Day -> [(TerminateContractField, Text)]
terminateContractFields ref today =
    [ (TerminateContractContract, ref)
    , (TerminateContractTerminatedOn, showDay today)
    , (TerminateContractReason, mempty)
    ]


terminateContractUseCase
    :: Form TerminateContractField
    -> Either [FieldError TerminateContractField] (UseCase TerminateContractResponse)
terminateContractUseCase form =
    (\r env s -> terminateContract env s r)
        <$> toEither
            ( TerminateContractRequest
                <$> text form TerminateContractContract
                <*> date form TerminateContractTerminatedOn
                <*> text form TerminateContractReason
            )
