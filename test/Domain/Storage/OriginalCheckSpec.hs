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
