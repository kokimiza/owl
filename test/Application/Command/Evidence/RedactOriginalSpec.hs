-- | 原本の例外的な削除の宣言（DEC-022）。
module Application.Command.Evidence.RedactOriginalSpec (spec) where

import Test.Hspec

import Application.Command.Compliance.ClassifyEvidence (classifyEvidence)
import Application.Command.Env
import Application.Command.Evidence.RedactOriginal
import Application.Command.Evidence.RegisterEvidence (registerEvidence)
import Application.Port.Compliance.ClassifyEvidence (ClassifyEvidenceRequest (..))
import Application.Port.Evidence.RedactOriginal
import Application.Port.Resolve.Error (RequestError (..))
import Application.Port.Resolve.Reference
import Domain.Book
import Domain.Evidence (artifactId, findEvidence, originalArtifact)
import Domain.Redaction (isRedacted)
import Support.AppFixtures
import Support.Fixtures (expectJust)

import Domain.Preservation qualified as P


spec :: Spec
spec = describe "redactOriginal" $ do
    it "DEC-022 records the deletion once and keeps the evidence itself" $ do
        s <- bookCreated
        c <- expectCommitted (registerEvidence (envOn 4) s (evidenceRequest 'b'))
        let
            state = committedState c
            evidence = freshId 1 (envOn 4)
        classified <-
            expectCommitted
                ( classifyEvidence
                    (envOn 5)
                    state
                    (ClassifyEvidenceRequest (shown state evidence) P.NonStatutoryReference "控え")
                )
        let
            request = RedactOriginalRequest (shown state evidence) "本人の求め"
        deleted <- expectCommitted (redactOriginal (envOn 6) (committedState classified) request)
        kept <- expectJust "evidence" (findEvidence evidence (bookEvidence (committedState deleted)))
        isRedacted (artifactId (originalArtifact kept)) (bookRedactions (committedState deleted))
            `shouldBe` True
        redactOriginal (envOn 7) (committedState deleted) request `shouldSatisfy` isRejected
    it "requires a reason and a known evidence" $ do
        s <- bookCreated
        requestErrors (redactOriginal (envOn 4) s (RedactOriginalRequest "EVD-00000000" ""))
            `shouldBe` [UnknownReference "EVD-00000000", EmptyReason "理由"]
    where
        shown state = displayEvidenceIn (bookEvidence state)
