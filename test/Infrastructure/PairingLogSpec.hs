-- | 参加の失敗の記録（設計書 9.10.3）。
module Infrastructure.PairingLogSpec (spec) where

import Data.Containers.ListUtils (nubOrd)
import Data.Time.Calendar (fromGregorian)
import Data.Time.Clock (UTCTime (..))
import System.FilePath ((</>))
import Test.Hspec

import Data.Text qualified as T
import Data.Text.IO qualified as TIO

import Domain.Membership (InviteId, PairingFailure (..))
import Domain.Shared.Id (displayId)
import Infrastructure.PairingLog
import Support.Fixtures (mkId)
import Support.TempDir (withTempDir)


spec :: Spec
spec = describe "FR-MEM-002 9.10.3 参加の失敗の記録" $ do
    let
        at = UTCTime (fromGregorian 2027 1 4) 0
        invite = mkId 42 :: InviteId
    it "distinguishes every reason, with the time and the invitation" $ do
        let
            lines' = map (formatPairingFailure at invite) [minBound .. maxBound]
        length (nubOrd lines') `shouldBe` length [minBound .. maxBound :: PairingFailure]
        all (T.isInfixOf "2027-01-04T00:00:00Z") lines' `shouldBe` True
        all (T.isInfixOf (displayId invite)) lines' `shouldBe` True
        all (not . T.isInfixOf "\n") lines' `shouldBe` True
    it "keeps the log in the device-local folder, outside the book" $
        pairingLogFile "book" `shouldBe` "book" </> ".owl" </> "logs" </> "pairing.log"
    it "appends one line per failure, keeping the earlier ones" $
        withTempDir \root -> do
            logPairingFailure root invite HmacMismatch
            logPairingFailure root invite FingerprintDeclined
            written <- T.lines <$> TIO.readFile (pairingLogFile root)
            length written `shouldBe` 2
            map (T.isInfixOf (formatReason HmacMismatch)) written `shouldBe` [True, False]
            map (T.isInfixOf (formatReason FingerprintDeclined)) written `shouldBe` [False, True]
    where
        formatReason = T.pack . show
