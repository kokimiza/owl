-- | 原本の照合の合否（設計書 6.21.3）。
module Domain.Storage.OriginalCheckSpec (spec) where

import Data.Foldable (for_, toList)
import Data.Time.Calendar (fromGregorian)
import Data.Time.Clock (UTCTime (..))
import Test.Hspec

import Domain.Shared.Actor (declaredUser)
import Domain.Shared.Digest (ContentHash, sha256Text)
import Domain.Storage
import Support.Fixtures (mkId)


expected, other :: ContentHash
expected = sha256Text "原本"
other = sha256Text "別の内容"


checked :: Either VerificationResult ContentHash -> ReadCheck
checked =
    checkRead
        (mkId 1, mkId 2, mkId 3)
        (mkId 9)
        (UTCTime (fromGregorian 2027 4 1) 0)
        (declaredUser "owner")
        expected


results :: ReadCheck -> [(VerificationKind, VerificationResult)]
results = map (\v -> (verificationKind v, verificationResult v)) . toList . readVerifications


spec :: Spec
spec = describe "FR-STG-003 ST2 読み出した原本の照合" $ do
    it "passes only when the content that was read has the expected hash" $ do
        results (checked (Right expected))
            `shouldBe` [(StorageObjectExists, Passed), (StorageObjectReadable, Passed), (ContentHashVerified, Passed)]
        results (checked (Right other))
            `shouldBe` [ (StorageObjectExists, Passed)
                       , (StorageObjectReadable, Passed)
                       , (ContentHashVerified, Failed HashMismatch)
                       ]
    it "reports a missing original as missing, and any other failure as not telling whether it exists" $ do
        results (checked (Left (Failed ObjectNotFound)))
            `shouldBe` [ (kind, Failed ObjectNotFound)
                       | kind <- [StorageObjectExists, StorageObjectReadable, ContentHashVerified]
                       ]
        for_ [AccessDenied, StorageUnreachable, ReadError] \failure ->
            results (checked (Left (Failed failure)))
                `shouldBe` [ (StorageObjectExists, NotPerformed "ExistenceUnknown")
                           , (StorageObjectReadable, Failed failure)
                           , (ContentHashVerified, Failed failure)
                           ]
    it "never calls an original that could not be read online" $ do
        readAvailability (checked (Right other)) `shouldBe` Online
        readAvailability (checked (Left (Failed ReadError))) `shouldBe` Unknown
    it "records both hashes, the method and a result consistent with them" $ do
        let
            contentOf = filter ((== ContentHashVerified) . verificationKind) . toList . readVerifications . checked
        [(expectedHash v, observedHash v, verificationMethod v) | v <- contentOf (Right other)]
            `shouldBe` [(Just expected, Just other, "sha256/evidence/1")]
        [(expectedHash v, observedHash v) | v <- contentOf (Left (Failed ReadError))]
            `shouldBe` [(Just expected, Nothing)]
        concatMap contentOf [Right expected, Right other] `shouldSatisfy` all hashConsistent

    describe "ST4 所在の記録から導く原本の状態" $ do
        let
            at n = UTCTime (fromGregorian 2027 4 1) (fromInteger n)
            input = LocationInput (mkId 1) (mkId 2) (mkId 3) (SealedLocator "") "owner" 1
            place n = registerLocation (mkId n) input (at 0)
            read' n outcome =
                addVerification
                    (checkContent (mkId (100 + fromInteger n)) (mkId 9) (at n) (declaredUser "owner") expected outcome)
            matched n = read' n (Right expected)
            matching = checkContent (mkId 100) (mkId 9) (at 1) (declaredUser "owner") expected (Right expected)
            altered n = read' n (Right other)
            missing n = read' n (Left (Failed ObjectNotFound))
            unreachable n = read' n (Left (Failed StorageUnreachable))
        it "is unchecked without a location or a performed check" $ do
            deriveOriginalStanding [] `shouldBe` OriginalUnchecked
            deriveOriginalStanding [place 1] `shouldBe` OriginalUnchecked
            deriveOriginalStanding [unreachable 1 (place 1)] `shouldBe` OriginalUnchecked
            deriveOriginalStanding [read' 1 (Left (NotPerformed "Unsupported")) (place 1)]
                `shouldBe` OriginalUnchecked
            -- 読み出せただけでは、内容を確かめたことにならない
            deriveOriginalStanding
                [addVerification (matching {verificationKind = StorageObjectReadable}) (place 1)]
                `shouldBe` OriginalUnchecked
        it "tells what the check found" $ do
            deriveOriginalStanding [matched 1 (place 1)] `shouldBe` OriginalVerified
            deriveOriginalStanding [altered 1 (place 1)] `shouldBe` OriginalAltered
            deriveOriginalStanding [missing 1 (place 1)] `shouldBe` OriginalMissing
            deriveOriginalStanding [addObservation Missing (at 1) (place 1)] `shouldBe` OriginalMissing
        it "follows the latest check, whichever was recorded first" $ do
            deriveOriginalStanding [matched 2 (altered 1 (place 1))] `shouldBe` OriginalVerified
            deriveOriginalStanding [matched 2 (missing 1 (place 1))] `shouldBe` OriginalVerified
            deriveOriginalStanding [altered 2 (matched 1 (place 1))] `shouldBe` OriginalAltered
            deriveOriginalStanding [matched 1 (altered 2 (place 1))] `shouldBe` OriginalAltered
        it "keeps the last conclusion when a later attempt could not read the original" $ do
            deriveOriginalStanding [unreachable 2 (altered 1 (place 1))] `shouldBe` OriginalAltered
            deriveOriginalStanding [unreachable 3 (missing 2 (matched 1 (place 1)))] `shouldBe` OriginalMissing
        it "does not let a good copy hide an altered or missing one, whatever the order" $
            for_ [id, reverse] \order -> do
                deriveOriginalStanding (order [matched 1 (place 1), altered 1 (place 2)]) `shouldBe` OriginalAltered
                deriveOriginalStanding (order [matched 1 (place 1), addObservation Missing (at 2) (place 2)])
                    `shouldBe` OriginalMissing
                deriveOriginalStanding (order [matched 1 (place 1), place 2]) `shouldBe` OriginalVerified
