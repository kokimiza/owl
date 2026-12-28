-- | 捨てた後の証言（FR-EYR-123、127、設計書 11.6）。捨てたことを、巻き戻しと取り違えない。
module ShedWitnessSpec (spec) where

import Data.ByteString (ByteString)
import Data.Foldable (for_)
import Data.IORef
import Test.Hspec

import Data.ByteString qualified as BS
import Data.Map.Strict qualified as Map

import Exchanging
import Eyrie
import Eyrie.Digest (sha256Commit)
import Eyrie.Format.Discards
import Eyrie.Format.Message (Parcel (..), renderParcel)
import Eyrie.Store
import Eyrie.Testing.Disk
import Eyrie.Testing.Passbook
import FormatSamples (expected, nameOf, nonceOf)
import Passbooks
import Sharing


spec :: Spec
spec = describe "捨てた後の証言" do
    it "FR-EYR-127 証言した分岐を捨てて開き直しても、続きの番号で証言できる" do
        (old, small) <- witnessedThenShed noDiscards
        _ <- onDisk small \store -> do
            r <- opening store
            compareWith r (theFounder r) (Just old) `shouldReturn` Right PastControl
            next <- attest r (theFounder r) (signerFor "founder") [old] >>= either (fail . show) pure
            compareWith r (theFounder r) (Just next) `shouldReturn` Right SameAsControl
            -- 番号が進んだので、前の証言は古い
            told r [old] >>= (`shouldBe` [Outdated (theFounder r) 1])
        pure ()

    it "FR-EYR-127 自分の証言がほかの端末から戻っても、巻き戻しとは言わない" do
        (old, small) <- witnessedThenShed noDiscards
        _ <- onDisk small \store -> opening store >>= (`told` [old]) >>= (`shouldBe` [])
        pure ()

    it "FR-EYR-127 一覧がいっぱいで名前を残せなくても、同じ" do
        (old, small) <- witnessedThenShed crowded
        (r, _) <- onDisk small opening
        unnamed (discarded r) `shouldSatisfy` (> 0)
        _ <- onDisk small \store -> do
            r' <- opening store
            told r' [old] >>= (`shouldBe` [])
            attest r' (theFounder r') (signerFor "founder") [old]
                >>= (`shouldSatisfy` either (const False) (const True))
        pure ()

    it "FR-EYR-127 上限を大きくして一覧を空にしても、受け取り直すまでの間、同じ" do
        (old, small) <- witnessedThenShed noDiscards
        (_, wider) <- onDisk small \store -> opening store >>= shedding 1_000_000
        _ <- onDisk wider \store -> do
            r <- opening store
            letGoBy (discarded r) `shouldBe` Map.empty
            told r [old] >>= (`shouldBe` [])
            attest r (theFounder r) (signerFor "founder") [old]
                >>= (`shouldSatisfy` either (const False) (const True))
        pure ()

    it "FR-EYR-036 控えが一つ前の証言で、その先端が捨てた分の途中にあっても、同じ" do
        (_, disk) <- flooded 6
        root <- fst <$> onDisk (onlyRoot disk) opening
        envelopes <- sentTo root disk
        _ <- onDisk (onlyRoot disk) \store -> do
            half <- opening store >>= (`taking` take 4 envelopes)
            control <- attesting (recordNow half)
            whole <- recordNow <$> taking (recordNow half) (drop 4 envelopes)
            latest <- attesting whole
            latest `shouldNotBe` control
            small <- shedding 0 whole
            sum (fst <$> letGoBy (discarded small)) `shouldBe` 6
            compareWith small (theFounder small) (Just control) `shouldReturn` Right PastControl
        pure ()

    it "FR-EYR-036 FR-EYR-127 捨てた後でも、本当の巻き戻しは見つける" do
        for_ [noDiscards, crowded] \earlier -> do
            (_, small) <- witnessedThenShed earlier
            (control, _) <- onDisk small \store ->
                opening store >>= deposits 2 >>= \r ->
                    attest r (theFounder r) (signerFor "founder") [] >>= either (fail . show) pure
            _ <- onDisk small \store -> do
                r <- opening store
                compareWith r (theFounder r) (Just control) `shouldReturn` Right BeforeControl
                told r [control] >>= (`shouldBe` [RolledBack 2])
                attest r (theFounder r) (signerFor "founder") [control] >>= (`shouldBe` Left (Behind 2))
            pure ()
    where
        attesting r = attest r (theFounder r) (signerFor "founder") [] >>= either (fail . show) pure
        shedding allowance r = shed r (theFounder r) allowance >>= outcome


-- | 自分の証言が一つの伝文で届いたときに、分かること。
told :: Passbook -> [ByteString] -> IO [Finding]
told r ones = do
    noticed <- newIORef []
    _ <-
        receivingWith
            (\got -> writeIORef noticed (findings got))
            r
            theFounder
            [renderParcel (Parcel [] ones [])]
    readIORef noticed


-- | 失効した端末の分を受け取って証言した後、それをすべて捨てた記録。前から捨ててあるものを渡す。
witnessedThenShed :: Discards -> IO (ByteString, Disk)
witnessedThenShed earlier = do
    (_, disk) <- flooded 6
    (old, witnessed) <- onDisk disk \store -> do
        r <- opening store
        attest r (theFounder r) (signerFor "founder") [] >>= either (fail . show) pure
    let
        key = expected "鍵" (sampleRecordKey 1)
        listing = expected "一覧" (sealDiscards key bookName (nameOf 70) (nonceOf 70) earlier)
    (_, small) <- onDisk (putFile (placeOf DiscardsFile) listing witnessed) \store ->
        opening store >>= \r -> shed r (theFounder r) 0 >>= outcome
    pure (old, small)


-- | 名前の順で先に来るものだけで、いっぱいになった一覧。
crowded :: Discards
crowded =
    noDiscards {
        listed =
            Map.fromList [(i, Discard (nameOf 71) (Principal i 0) 1) | n <- [0 .. 9_999], Just i <- [early n]]
        }
    where
        early :: Int -> Maybe CommitId
        early n =
            commitId
                sha256Commit
                (BS.replicate 28 0 <> BS.pack [0, 0, fromIntegral (n `div` 256), fromIntegral (n `mod` 256)])
