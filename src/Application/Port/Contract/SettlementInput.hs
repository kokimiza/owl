-- | 支払いの内訳の入力（FR-SCH-006・007）。候補の作成と対応付けが共有する。
module Application.Port.Contract.SettlementInput
    ( BasisChoice (..)
    , resolveBasis
    )
where

import Data.Text (Text)

import Application.Port.Resolve.Error (RequestError)
import Application.Port.Resolve.Value (resolveReason)
import Domain.Contract (BasisInput (..))


-- | 内訳の根拠の選び方。合意なら、その内容。
data BasisChoice = ContractTerms | Agreement Text | LegalOrder
    deriving stock (Eq, Show)


resolveBasis :: BasisChoice -> Either [RequestError] BasisInput
resolveBasis = \case
    ContractTerms -> Right ByContract
    Agreement text -> ByAgreement <$> resolveReason "agreement" text
    LegalOrder -> Right ByLaw
