-- | プレゼンター：記録の主体の名前と、本人確認の段（FR-ACT-003、設計書 6.25.2）。
module Interface.Presenter.Actor.Subject
    ( subjectText
    )
where

import Data.Text (Text)

import Domain.Actor.Approval (ClaimStrength (..))
import Interface.Catalog.Cli.Actor
import Interface.Catalog.Language (Language)
import Query.ActorView (SubjectView (..))


-- | 段は必ず文字で示し、下の段を上の段として見せない（AU6）。利用者以外（システム・規則）は名前だけを出す。
subjectText :: Language -> SubjectView -> Text
subjectText lang (SubjectView name strength) = case strength of
    Nothing -> name
    Just DeclaredClaim -> subjectDeclaredText lang name
    Just RegisteredClaim -> subjectRegisteredText lang name
    Just SignedInClaim -> subjectSignedInText lang name
    Just ApprovedClaim -> subjectApprovedText lang name
