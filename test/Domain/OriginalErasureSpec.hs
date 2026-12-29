module Domain.OriginalErasureSpec (spec) where

import Data.Time.Calendar (fromGregorian)
import Data.Time.Clock (UTCTime (..))
import Test.Hspec

import Data.Set qualified as Set

import Domain.Book.Context (findUsableLocations, isOriginalRedacted)
import Domain.Book.State (emptyBookState, withOriginalErasure)
import Domain.OriginalErasure
import Domain.Shared.Digest
import Domain.Shared.Epoch (Epoch (..))
import Domain.Shared.Id (Id, Kind (KArtifact, KBook, KEvidence, KPeer, KTx))
import Domain.Storage.Location (LocationId)
import Support.Fixtures (mkId)


spec :: Spec
spec = describe "original erasure seals" do
    it "makes the original unavailable as soon as a verified seal is applied" do
        let
            state = emptyOriginalErasure
            sealed = applyOriginalErasureSeal seal state
        case sealed of
            Left problem -> expectationFailure (show problem)
            Right result -> do
                shouldBe (originalIsErased evidence artifact result) True
                shouldBe (pendingLocations identifier result) [firstLocation, secondLocation]

    it "blocks original access when the erasure state is unconfirmed" do
        shouldBe (originalIsErased evidence artifact unconfirmedOriginalErasure) True

    it "blocks original locations when the sidecar cannot be verified" do
        let
            state = withOriginalErasure unconfirmedOriginalErasure emptyBookState
        shouldBe (isOriginalRedacted evidence state) True
        shouldBe (findUsableLocations evidence state) []

    it "merges multiple attestations for the same logical seal" do
        result <- expectSeal
        let
            another = seal {erasureSealAttestation = OriginalErasureAttestation anotherPeer (Epoch 1) later}
        merged <- either (fail . show) pure (applyOriginalErasureSeal another result)
        shouldBe (sealsOf merged) [body]
        shouldBe (Set.size (attestationsOf identifier merged)) 2

    it "rejects a different seal for the same declaration and artifact" do
        let
            conflictingBody = body {sealId = otherIdentifier}
            conflicting = seal {erasureSealBody = conflictingBody}
            initial = emptyOriginalErasure
            seeded = applyOriginalErasureSeal seal initial
        state <- either (fail . show) pure seeded
        shouldBe (applyOriginalErasureSeal conflicting state) (Left ConflictingSealForDeclaration)

    it "allows concurrent seals in the same unconfirmed sequence" do
        result <- expectSeal
        let
            concurrentBody =
                body {
                    sealId = otherIdentifier
                    , sealEvidence = otherEvidence
                    , sealArtifact = otherArtifact
                    , sealDeclarationTx = otherTx
                    }
            concurrent = seal {erasureSealBody = concurrentBody}
        merged <- either (fail . show) pure (applyOriginalErasureSeal concurrent result)
        shouldBe (length (sealsOf merged)) 2
        shouldBe (nextSealSequence merged) 2

    it "requires seals to form a contiguous append-only sequence" do
        shouldBe
            (applyOriginalErasureSeal (seal {erasureSealBody = body {sealSequence = 3}}) emptyOriginalErasure)
            (Left SealSequenceGap)
        result <- expectSeal
        shouldBe (nextSealSequence result) 2

    it "only accepts completion attestations for locations in a known seal" do
        result <- expectSeal
        let
            valid = OriginalLocationErased identifier firstLocation (OriginalLocationAttestation peer (Epoch 1) now)
            outside = valid {erasedLocation = outsideLocation}
            unknown = valid {erasedSealId = otherIdentifier}
        shouldBe (applyOriginalLocationErased unknown result) (Left UnknownErasureSeal)
        shouldBe (applyOriginalLocationErased outside result) (Left LocationOutsideErasureSeal)
        completed <- either (fail . show) pure (applyOriginalLocationErased valid result)
        shouldBe (pendingLocations identifier completed) [secondLocation]

    it "keeps completion monotonic and idempotent" do
        result <- expectSeal
        let
            done = OriginalLocationErased identifier firstLocation (OriginalLocationAttestation peer now)
        once <- either (fail . show) pure (applyOriginalLocationErased done result)
        twice <- either (fail . show) pure (applyOriginalLocationErased done once)
        shouldBe twice once
        shouldBe (pendingLocations identifier twice) [secondLocation]
    where
        book = mkId 1 :: Id 'KBook
        evidence = mkId 3 :: Id 'KEvidence
        artifact = mkId 4 :: Id 'KArtifact
        tx = mkId 5 :: Id 'KTx
        peer = mkId 6 :: Id 'KPeer
        anotherPeer = mkId 7 :: Id 'KPeer
        firstLocation = mkId 8 :: LocationId
        secondLocation = mkId 9 :: LocationId
        outsideLocation = mkId 10 :: LocationId
        identifier = sha256 "seal" :: OriginalErasureSealDigest
        otherIdentifier = sha256 "other seal" :: OriginalErasureSealDigest
        otherEvidence = mkId 11 :: Id 'KEvidence
        otherArtifact = mkId 12 :: Id 'KArtifact
        otherTx = mkId 13 :: Id 'KTx
        content = sha256 "original" :: ContentHash
        txDigest = sha256 "declaration" :: TxDigest
        now = UTCTime (fromGregorian 2026 12 29) 0
        later = UTCTime (fromGregorian 2026 12 30) 0
        body =
            OriginalErasureSealBody
                identifier
                1
                book
                evidence
                artifact
                content
                tx
                txDigest
                (Set.fromList [firstLocation, secondLocation])
        seal = OriginalErasureSeal body (OriginalErasureAttestation peer (Epoch 1) now)
        expectSeal =
            either
                (fail . show)
                pure
                (applyOriginalErasureSeal seal emptyOriginalErasure)
