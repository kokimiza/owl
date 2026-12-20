-- | コントローラー：契約書の証憑の紐付け解除（FR-CTR-004）。入力欄を 'UnlinkContractEvidenceRequest' に詰め替える。
module Interface.Controller.Contract.UnlinkContractEvidence
    ( UnlinkContractEvidenceField (..)
    , unlinkContractEvidenceFields
    , unlinkContractEvidenceUseCase
    )
where

import Data.Text (Text)

import Application.Command.Contract.UnlinkContractEvidence (unlinkContractEvidence)
import Application.Port.Contract.UnlinkContractEvidence
import Domain.Shared.Validation (toEither)
import Interface.Controller.Form


data UnlinkContractEvidenceField
    = UnlinkContractEvidenceContract
    | UnlinkContractEvidenceEvidence
    | UnlinkContractEvidenceReason
    deriving stock (Bounded, Enum, Eq, Ord, Show)


unlinkContractEvidenceFields :: Text -> [(UnlinkContractEvidenceField, Text)]
unlinkContractEvidenceFields ref =
    [ (UnlinkContractEvidenceContract, ref)
    , (UnlinkContractEvidenceEvidence, mempty)
    , (UnlinkContractEvidenceReason, mempty)
    ]


unlinkContractEvidenceUseCase
    :: Form UnlinkContractEvidenceField
    -> Either [FieldError UnlinkContractEvidenceField] (UseCase UnlinkContractEvidenceResponse)
unlinkContractEvidenceUseCase form =
    (\r env s -> unlinkContractEvidence env s r)
        <$> toEither
            ( UnlinkContractEvidenceRequest
                <$> text form UnlinkContractEvidenceContract
                <*> text form UnlinkContractEvidenceEvidence
                <*> text form UnlinkContractEvidenceReason
            )
