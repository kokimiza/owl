-- | 紙の原本の廃棄の評価（FR-SCN-002）。
module Domain.Preservation.Compliance.Disposal
    ( PaperDisposalAssessment (..)
    , assessPaperDisposal
    )
where

import Data.Data (Data)
import GHC.Generics (Generic)

import Domain.Preservation.Compliance.Finding


{- | 紙の原本の廃棄の評価（FR-SCN-002）。

OWL の判定だけで廃棄を勧めない。要件を満たした評価でも、廃棄するかどうかは
利用者が要件と運用を確認して決めることとして、満たしたことだけを示す。
-}
data PaperDisposalAssessment
    = -- | 法令上の保存義務がない区分（廃棄の評価の対象でない）
      PaperDisposalNotAssessed
    | PaperDisposalRequirementsUnmet
    | PaperDisposalNeedsReview
    | -- | スキャナ保存の要件を満たした評価がある（廃棄の勧めではない）
      PaperDisposalRequirementsMet
    deriving stock (Bounded, Data, Enum, Eq, Generic, Show)


assessPaperDisposal :: ComplianceResult -> PaperDisposalAssessment
assessPaperDisposal = \case
    Compliant -> PaperDisposalRequirementsMet
    PartiallyCompliant -> PaperDisposalRequirementsUnmet
    NonCompliant -> PaperDisposalRequirementsUnmet
    NotApplicable -> PaperDisposalNotAssessed
    NeedsReview -> PaperDisposalNeedsReview
    NotEvaluated -> PaperDisposalNeedsReview
    NotJudged -> PaperDisposalNeedsReview
