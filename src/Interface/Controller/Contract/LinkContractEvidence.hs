-- | コントローラー：契約書の証憑の紐付け（FR-CTR-004）。入力欄を 'LinkContractEvidenceRequest' に詰め替える。
module Interface.Controller.Contract.LinkContractEvidence
    ( LinkContractEvidenceField (..)
    , linkContractEvidenceFields
    , linkContractEvidenceUseCase
    )
where

import Data.Text (Text)

import Application.Command.Contract.LinkContractEvidence (linkContractEvidence)
import Application.Port.Contract.LinkContractEvidence
import Domain.Shared.Validation (toEither)
import Interface.Controller.Form


data LinkContractEvidenceField
    = LinkContractEvidenceContract
    | LinkContractEvidenceEvidence
    | LinkContractEvidenceReason
    deriving stock (Bounded, Enum, Eq, Ord, Show)


linkContractEvidenceFields :: Text -> [(LinkContractEvidenceField, Text)]
linkContractEvidenceFields ref =
    [ (LinkContractEvidenceContract, ref)
    , (LinkContractEvidenceEvidence, mempty)
    , (LinkContractEvidenceReason, mempty)
    ]


linkContractEvidenceUseCase
    :: Form LinkContractEvidenceField
    -> Either [FieldError LinkContractEvidenceField] (UseCase LinkContractEvidenceResponse)
linkContractEvidenceUseCase form =
    (\r env s -> linkContractEvidence env s r)
        <$> toEither
            ( LinkContractEvidenceRequest
                <$> text form LinkContractEvidenceContract
                <*> text form LinkContractEvidenceEvidence
                <*> text form LinkContractEvidenceReason
            )
