-- | 原本の例外的な削除の宣言（DEC-022）。
module Application.Command.Evidence.RedactOriginalSpec (spec) where

import Data.Either (isRight)
import Data.List.NonEmpty (NonEmpty (..))
import Test.Hspec

import Data.Set qualified as Set

import Application.Command.Compliance.ClassifyEvidence (classifyEvidence)
import Application.Command.Env
import Application.Command.Evidence.RedactOriginal
import Application.Command.Evidence.RegisterEvidence (registerEvidence)
import Application.Command.Run (commitCommands)
import Application.Port.Compliance.ClassifyEvidence (ClassifyEvidenceRequest (..))
import Application.Port.Evidence.RedactOriginal
import Application.Port.Resolve.Error (RequestError (..))
import Application.Port.Resolve.Reference
import Domain.Book
import Domain.Evidence (artifactId, findEvidence, originalArtifact)
import Domain.Redaction (isRedacted)
import Support.AppFixtures
import Support.Fixtures (expectJust, mkId)

import Domain.Preservation qualified as P
import Domain.Storage qualified as S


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
        -- ファイルが残っている間に見つけても、開ける原本として登録し直さない
        identity <- expectJust "a storage identity" (S.mkStorageIdentity "volume:0f3c-55aa")
        let
            locating =
                WriteStorage (S.RegisterStorage (mkId 902) (S.StorageInput S.ExternalDisk identity Set.empty []))
                    :| [ WriteStorage
                            ( S.RegisterLocation
                                (mkId 903)
                                ( S.LocationInput
                                    evidence
                                    (artifactId (originalArtifact kept))
                                    (mkId 902)
                                    (S.SealedLocator "x")
                                    "本人"
                                    0
                                )
                                (envRecordedAt (envOn 8))
                            )
                       ]
            locatedIn from = commitCommands (envOn 8) from locating
        locatedIn (committedState classified) `shouldSatisfy` isRight
        locatedIn (committedState deleted) `shouldSatisfy` isRejected
    it "requires a reason and a known evidence" $ do
        s <- bookCreated
        requestErrors (redactOriginal (envOn 4) s (RedactOriginalRequest "EVD-00000000" ""))
            `shouldBe` [UnknownReference "EVD-00000000", EmptyReason "理由"]
    where
        shown state = displayEvidenceIn (bookEvidence state)
