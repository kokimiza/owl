-- | 鍵の置き場、封筒、復旧の鍵（packages/eyrie/docs/design/11-owl-interplay.md 11.1）。
module Infrastructure.Lineage.KeyRingSpec (spec) where

import Data.Bits (xor)
import Data.ByteArray (ScrubbedBytes)
import Data.Foldable (for_)
import Eyrie
import Test.Hspec

import Data.ByteArray qualified as BA
import Data.ByteString qualified as BS
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.UUID.Types qualified as UUID
import Steady.X25519 qualified as X25519

import Domain.Membership (PeerId)
import Domain.Shared.Id (Id (..))
import Infrastructure.Crypto.KeyStore
import Infrastructure.Crypto.Recovery (newRecoveryCode)
import Infrastructure.Lineage.Envelope
import Infrastructure.Lineage.KeyRing
import Infrastructure.Lineage.RecoveryKey
import Support.Fixtures
import Support.Store (memoryKeyStore)


raw :: Int -> ScrubbedBytes
raw n = BA.convert (BS.replicate 32 (fromIntegral n))


-- | 鍵交換の鍵を置いた端末と、その公開鍵。
deskOf :: Int -> IO (Desk, BS.ByteString)
deskOf n = do
    store <- memoryKeyStore
    exchange <- X25519.generateSecretKey
    let
        Id book = mkId 700 :: Id k
        peer = mkId n :: PeerId
        Id peerRaw = peer
    writeKey store book peerRaw ExchangeKey (BA.convert exchange) >>= (`shouldBe` Right ())
    pure (Desk (mkId 700) peer store, BA.convert (X25519.toPublic exchange))


spec :: Spec
spec = describe "Infrastructure.Lineage.KeyRing" do
    let
        kept desk n = keepRecordKey desk (raw n) >>= expectRight "鍵の名前"
        delivered from attached wanted = wrapMissing from attached (Set.fromList wanted) >>= expectRight "封筒"
        damaged one at =
            one {
                payload =
                    BS.pack (zipWith (\i b -> if i == at then b `xor` 1 else b) [0 ..] (BS.unpack (payload one)))
                }

    it "FR-EYR-023 原本の鍵は記録の鍵から導き、鍵が替われば替わる" do
        (desk, _) <- deskOf 1
        (other, _) <- deskOf 2
        name <- kept desk 7
        same <- kept other 7
        name `shouldBe` same
        one <- originalKey desk name >>= expectRight "原本の鍵"
        two <- originalKey other same >>= expectRight "別の端末の原本の鍵"
        one `shouldBe` two
        one `shouldNotBe` Just (raw 7)
        rotated <- kept desk 8
        rotatedKey <- originalKey desk rotated >>= expectRight "替わった後の原本の鍵"
        rotatedKey `shouldNotBe` one

    it "FR-EYR-023 並行して作った二つの鍵は、違う名前で両方残る" do
        (desk, _) <- deskOf 1
        a <- newRecordKey desk >>= expectRight "一つ目"
        b <- newRecordKey desk >>= expectRight "二つ目"
        a `shouldNotBe` b
        for_ [a, b] \name -> do
            found' <- heldKey desk name >>= expectRight "置き場" >>= expectJust "鍵"
            BA.length found' `shouldBe` 32

    it "参加時は空・宛先違い・破損した封筒の混在を拒否し、有効な鍵も先に取り込まない" do
        (here, _) <- deskOf 1
        (there, to) <- deskOf 2
        (stranger, _) <- deskOf 3
        name <- kept here 5
        sent <- delivered here [] [Addressed name to]
        takePairKeys there [] `shouldReturn` Right False
        takePairKeys stranger sent `shouldReturn` Right False
        takePairKeys there (sent <> map (\one -> damaged one (90 :: Int)) sent) `shouldReturn` Right False
        heldKey there name `shouldReturn` Right Nothing
        takePairKeys there sent `shouldReturn` Right True
        takePairKeys there sent `shouldReturn` Right True
        takePairKeys there (map (\one -> damaged one (90 :: Int)) sent) `shouldReturn` Right False

    it "封筒で渡した鍵を、受け取った端末だけが、名前を確かめて取り込む" do
        (here, _) <- deskOf 1
        (there, to) <- deskOf 2
        (stranger, _) <- deskOf 3
        name <- kept here 5
        sent <- delivered here [] [Addressed name to]
        length sent `shouldBe` 1
        takeDelivered there sent `shouldReturn` Right (Set.singleton name)
        (heldKey there name >>= expectRight "置き場") `shouldReturn` Just (raw 5)
        -- 二度目は、することがない
        takeDelivered there sent `shouldReturn` Right Set.empty
        takeDelivered stranger sent `shouldReturn` Right Set.empty
        (heldKey stranger name >>= expectRight "置き場") `shouldReturn` Nothing

    it "FR-EYR-020 封筒のどのバイトを変えても、取り込まない" do
        (here, _) <- deskOf 1
        (there, to) <- deskOf 2
        name <- kept here 5
        sent <- delivered here [] [Addressed name to]
        for_ sent \one ->
            for_ [0 .. BS.length (payload one) - 1] \at ->
                (at,) <$> takeDelivered there [damaged one at] `shouldReturn` (at, Right Set.empty)

    it "FR-EYR-020 違う鍵を、ほかの鍵の名前で包んだ封筒は、受け取らない" do
        (here, _) <- deskOf 1
        (there, to) <- deskOf 2
        name <- kept here 5
        lying <- wrapped (assured (deskRecord here)) (Addressed name to) (raw 6) >>= expectJust "封筒"
        takeDelivered there [lying] `shouldReturn` Right Set.empty

    it "別の記録のために包んだ封筒は、この記録の鍵の名前を付けても開かない" do
        (here, _) <- deskOf 1
        (there, to) <- deskOf 2
        name <- kept here 5
        moved <-
            wrapped (assured (recordName (BS.replicate 16 9))) (Addressed name to) (raw 5) >>= expectJust "封筒"
        takeDelivered there [moved] `shouldReturn` Right Set.empty

    it "足りない封筒だけを包み、持っていない鍵は飛ばす" do
        (here, _) <- deskOf 1
        (_, to) <- deskOf 2
        (elsewhere, other) <- deskOf 3
        name <- kept here 5
        unknown <- kept elsewhere 6
        first' <- delivered here [] [Addressed name to]
        more <- delivered here first' [Addressed name to, Addressed name other, Addressed unknown to]
        map addressed more `shouldBe` [Just (Addressed name other)]

    it "別の帳簿の封筒は、同じ鍵交換の鍵でも開かない" do
        (here, _) <- deskOf 1
        (there, to) <- deskOf 2
        name <- kept here 5
        sent <- delivered here [] [Addressed name to]
        let
            Id book = mkId 701 :: Id k
            Id peer = deskPeer there
            Id mine = deskBook there
        exchange <- readKey (deskStore there) mine peer ExchangeKey >>= expectRight "鍵" >>= expectJust "鍵"
        writeKey (deskStore there) book peer ExchangeKey exchange >>= (`shouldBe` Right ())
        takeDelivered there {deskBook = mkId 701} sent `shouldReturn` Right Set.empty

    describe "復旧の鍵" do
        let
            record = assured (recordName (BS.replicate 16 7))
            another = assured (recordName (BS.replicate 16 8))
        it "FR-MEM-005 封をした復旧コードだけで開き、同じ鍵に戻る" do
            [right, wrong] <- traverse (const newRecoveryCode) [(), ()]
            key <- newRecoveryKey
            sealed <- sealedRecovery record right key >>= expectRight "封"
            map recoveryVerifier (openedRecovery record right [sealed]) `shouldBe` [recoveryVerifier key]
            length (openedRecovery record wrong [sealed]) `shouldBe` 0
            length (openedRecovery another right [sealed]) `shouldBe` 0

        it "封筒のどのバイトを変えても、受取人として数えず、開かない" do
            code <- newRecoveryCode
            key <- newRecoveryKey
            sealed <- sealedRecovery record code key >>= expectRight "封"
            Map.keys (recoveryRecipients record [sealed]) `shouldBe` foldMap pure (recoveryVerifier key)
            Map.size (recoveryRecipients another [sealed]) `shouldBe` 0
            for_ [0 .. BS.length (payload sealed) - 1] \at -> do
                Map.size (recoveryRecipients record [damaged sealed at]) `shouldBe` 0
                length (openedRecovery record code [damaged sealed at]) `shouldBe` 0

        it "記録の鍵を、復旧の鍵あての封筒から取り戻せる" do
            (here, _) <- deskOf 1
            name <- kept here 5
            key <- newRecoveryKey
            code <- newRecoveryCode
            sealed <- sealedRecovery (assured (deskRecord here)) code key >>= expectRight "封"
            to <-
                expectJust
                    "公開鍵"
                    (foldr (const . Just) Nothing (recoveryRecipients (assured (deskRecord here)) [sealed]))
            sent <- delivered here [] [Addressed name to]
            map (unwrapped (assured (deskRecord here)) (recoveryExchange key)) sent
                `shouldBe` [Just (name, raw 5)]

    it "記録の名前は、帳簿の識別子と同じ（INV-016）" do
        (desk, _) <- deskOf 1
        let
            Id book = deskBook desk
        fmap show (deskRecord desk) `shouldBe` Just (filter (/= '-') (UUID.toString book))
