{- | Peer 認証・招待コード・鍵配布の異常系（設計書 6.22・9.8.3・9.10.2・9.10.3、AC-084）。
なりすまし・失効・Epoch 巻き戻し・招待の改変・鍵配布の中間者はすべて拒否する。
-}
module Infrastructure.MembershipSpec (spec) where

import Crypto.Error (CryptoFailable (..))
import Data.ByteString (ByteString)
import Data.Maybe (isNothing)
import Data.Time.Clock (UTCTime)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import Data.UUID.Types (UUID)
import System.Directory (doesFileExist, renameDirectory)
import System.FilePath ((</>))
import Test.Hspec

import Data.ByteArray qualified as BA
import Data.ByteString qualified as BS
import Data.Text qualified as T
import Data.UUID.Types qualified as UUID
import Steady.Ed25519 qualified as Ed
import Steady.X25519 qualified as X25519

import Domain.Book (BookId)
import Domain.Membership
import Domain.Shared.Epoch (Epoch (..))
import Domain.Shared.Id (Id (..))
import Infrastructure.Crypto.KeyStore (KeySlot (..), KeyStore, readKey, writeKey)
import Infrastructure.Membership
import Infrastructure.OpenBook.Peers (acceptPairResponse, revokeWithRotation)
import Query.NetworkPulse (ConnRole (..))
import Support.Fixtures (assured)
import Support.Store (memoryKeyStore)
import Support.TempDir (withTempDir)

import Support.ApprovalBook qualified as Approval
import Support.Devices qualified as D


spec :: Spec
spec = do
    describe "FR-MEM-003 AC-084 失効した端末から受け取らない（6.22.2）" do
        it "accepts only devices that are current members of the book" $
            D.withThree \code owner second third -> do
                session <- D.open owner
                _ <- revokeWithRotation session (Id (D.devicePeer third)) D.lost Nothing code >>= Approval.accepted
                let
                    accepts = isCurrentPeer (D.deviceKeys owner) (D.deviceRoot owner) (D.devicePeer owner)
                accepts (D.devicePeer third) `shouldReturn` False
                accepts stranger `shouldReturn` False
                accepts (D.devicePeer second) `shouldReturn` True
        it "requires the record even if a joined membership is present" $
            D.withThree \_ owner second _ -> do
                let
                    root = D.deviceRoot owner
                    check = isCurrentPeer (D.deviceKeys owner) root (D.devicePeer owner) (D.devicePeer second)
                check `shouldReturn` True
                saveJoinedMembership root (signedList validUntil)
                renameDirectory (root </> "record") (root </> "missing")
                check `shouldReturn` False
        it "discards the list saved at joining once the book records this device" $
            D.withThree \_ owner second _ -> do
                let
                    root = D.deviceRoot owner
                saveJoinedMembership root (signedList validUntil)
                _ <- isCurrentPeer (D.deviceKeys owner) root (D.devicePeer owner) (D.devicePeer second)
                doesFileExist (root </> ".owl" </> "state" </> "joined-membership.json") `shouldReturn` False
    describe "9.10.3 参加時の構成員の一覧（招待した端末の署名・期限）" do
        it "reads back a list signed by the pinned inviter until it expires" $ withTempDir \root -> do
            keys <- pinnedInviter ownSeed
            saveJoinedMembership root (signedList validUntil)
            fmap fst <$> loadJoinedMembership keys root claimed beforeExpiry book `shouldReturn` Just org
        it "does not use the list once it has expired" $ withTempDir \root -> do
            keys <- pinnedInviter ownSeed
            saveJoinedMembership root (signedList validUntil)
            loadJoinedMembership keys root claimed validUntil book >>= (`shouldSatisfy` isNothing)
        it "does not use a list whose content was changed after signing" $ withTempDir \root -> do
            keys <- pinnedInviter ownSeed
            -- 期限を延ばす改変（署名は元のまま）
            saveJoinedMembership
                root
                (signedList validUntil) {joinedValidUntil = posixSecondsToUTCTime 4000000000}
            loadJoinedMembership keys root claimed beforeExpiry book >>= (`shouldSatisfy` isNothing)
        it "rejects an unsigned change to the inviter's recovery choices" $ withTempDir \root -> do
            keys <- pinnedInviter ownSeed
            saveJoinedMembership root (signedList validUntil) {joinedRecoveries = ["another-recovery"]}
            loadJoinedMembership keys root claimed beforeExpiry book >>= (`shouldSatisfy` isNothing)
        it "does not use a list signed by a key other than the pinned inviter's" $ withTempDir \root -> do
            keys <- pinnedInviter strangerSeed
            saveJoinedMembership root (signedList validUntil)
            loadJoinedMembership keys root claimed beforeExpiry book >>= (`shouldSatisfy` isNothing)
        it "does not use a list made for another book" $ withTempDir \root -> do
            keys <- pinnedInviter ownSeed
            -- 署名は正しく、固定した鍵もこの帳簿にある。一覧だけが別の帳簿向け
            saveJoinedMembership
                root
                ( assured
                    ( signJoinedMembership
                        (BA.convert ownSeed)
                        org
                        otherBook
                        own
                        (Epoch 1)
                        validUntil
                        (findAllMembers state)
                        []
                    )
                )
            loadJoinedMembership keys root claimed beforeExpiry book >>= (`shouldSatisfy` isNothing)
        it "writes no key when the response fails after the pins were staged" $ withTempDir \root -> do
            (_, recipientKeys) <- setupKeys
            let
                -- 一覧の署名は正しいが、必要な記録の鍵がない。
                joined =
                    assured
                        (signJoinedMembership (BA.convert ownSeed) org book own (Epoch 1) validUntil joiningMembers [])
            accepted <-
                acceptPairResponse
                    recipientKeys
                    claimed
                    root
                    book
                    invite
                    own
                    (encodePairResponse joined [])
            either (const True) (const False) accepted `shouldBe` True
            readKey recipientKeys repository claimed (TrustedSigner own 1) `shouldReturn` Right Nothing
            readKey recipientKeys repository claimed (DataKey 1) `shouldReturn` Right Nothing
        it "has nothing when no list was saved" $ withTempDir \root -> do
            keys <- pinnedInviter ownSeed
            loadJoinedMembership keys root claimed beforeExpiry book >>= (`shouldSatisfy` isNothing)
    describe "Peer認証（FR-SYN-003・AC-084）" do
        it "登録済み端末の証明を受け入れる" do
            verify (proofAt (Epoch 2)) `shouldBe` True
        it "Exporterが違う接続では証明を再利用できない" do
            verifyPeerProof state org book own Listener claimed otherExporter (proofAt (Epoch 2))
                `shouldBe` False
        it "署名を改変した証明を拒否する" do
            verify (tamper (proofAt (Epoch 2))) `shouldBe` False
        it "未登録の端末を拒否する" do
            verifyPeerProof
                state
                org
                book
                own
                Listener
                stranger
                exporter
                (proofFor strangerSeed stranger (Epoch 2))
                `shouldBe` False
        it "他の組織・帳簿向けの証明を拒否する" do
            verifyPeerProof state otherOrg book own Listener claimed exporter (proofAt (Epoch 2))
                `shouldBe` False
            verifyPeerProof state org otherBook own Listener claimed exporter (proofAt (Epoch 2))
                `shouldBe` False
        it "役割が同じ側の証明を拒否する（反射）" do
            verifyPeerProof state org book own Dialer claimed exporter (proofAt (Epoch 2))
                `shouldBe` False
        it "失効前のEpochの証明は受け入れ、失効Epoch以降は拒否する（FR-MEM-003）" do
            verify (proofAt (Epoch 2)) `shouldBe` True
            verify (proofAt (Epoch 3)) `shouldBe` False
        it "FR-SYN-003 構成員の変更に追いついていない端末も、登録を知っている相手の新しいEpochの証明を受け入れる（拒否すると同期できず、追いつけない）" do
            let
                ahead seed = assured (signPeerProof (BA.convert seed) exporter own claimed org book (Epoch 9) Dialer)
                byBehind = verifyPeerProof state org book claimed Listener own exporter
            byBehind (ahead ownSeed) `shouldBe` True
            -- 手元の公開鍵で確かめられない署名は、Epoch が新しくても受け入れない
            byBehind (ahead strangerSeed) `shouldBe` False
        it "AC-084 失効を知っている端末と未登録の端末は、新しいEpochを名乗っても拒否する" do
            verify (proofAt (Epoch 4)) `shouldBe` False
            verifyPeerProof
                state
                org
                book
                own
                Listener
                stranger
                exporter
                (proofFor strangerSeed stranger (Epoch 9))
                `shouldBe` False
        it "形式の違う証明を拒否する" do
            verify BS.empty `shouldBe` False
            verify (BS.singleton 1) `shouldBe` False
            verify (BS.replicate 73 0) `shouldBe` False
            verify (BS.cons 2 (BS.drop 1 (proofAt (Epoch 2)))) `shouldBe` False
    describe "招待コード（9.10.3）" do
        it "符号化して読み戻せる。アドレスのドットとポートを保つ" do
            decodeInviteCode (encodeInviteCode invite) `shouldBe` Just invite
        it "秘密は表示に現れない" do
            show invite `shouldNotContain` T.unpack (T.take 16 (encodeInviteCode invite))
            show (codeSecret invite) `shouldNotContain` "01010101"
        it "改変・欠落したコードを拒否する" do
            decodeInviteCode "" `shouldBe` Nothing
            decodeInviteCode "owl-peer-invite/1" `shouldBe` Nothing
            decodeInviteCode (T.replace "owl-peer-invite/1" "owl-peer-invite/2" (encodeInviteCode invite))
                `shouldBe` Nothing
            decodeInviteCode (T.dropEnd 20 (encodeInviteCode invite)) `shouldBe` Nothing
    describe "ペアリングのHMAC（9.10.3）" do
        it "秘密・Exporter・鍵が違えば認証値が変わる" do
            let
                base = pairingHmac secret exporter inviteId signing exchange
            pairingHmac otherSecret exporter inviteId signing exchange `shouldNotBe` base
            pairingHmac secret otherExporter inviteId signing exchange `shouldNotBe` base
            pairingHmac secret exporter inviteId otherSigning exchange `shouldNotBe` base
            pairingHmac secret exporter inviteId signing otherExchange `shouldNotBe` base
    describe "鍵配布（9.8.3）" do
        it "包装した全版を受け取り側が開ける" do
            (wrapperKeys, recipientKeys) <- setupKeys
            wrapped <- wrapKeysForMember wrapperKeys repository own org (Epoch 2) (Id claimed) exchange 2
            case wrapped of
                Left e -> expectationFailure e
                Right envelopes -> do
                    length envelopes `shouldBe` 4
                    accepted <- acceptKeyEnvelopes recipientKeys repository claimed state envelopes
                    accepted `shouldBe` Right ()
                    dek <- readKey recipientKeys repository claimed (DataKey 2)
                    dek `shouldSatisfy` isJustBytes
        it "他の端末宛て・他の帳簿・他の組織の封筒を拒否する" do
            (wrapperKeys, recipientKeys) <- setupKeys
            Right (one : _) <-
                wrapKeysForMember wrapperKeys repository own org (Epoch 2) (Id claimed) exchange 1
            acceptKeyEnvelopes recipientKeys repository claimed state [one {envelopeRecipient = Id stranger}]
                >>= (`shouldSatisfy` isLeft)
            acceptKeyEnvelopes
                recipientKeys
                repository
                claimed
                state
                [one {envelopeRepository = otherRepository}]
                >>= (`shouldSatisfy` isLeft)
            acceptKeyEnvelopes recipientKeys repository claimed state [one {envelopeOrganization = otherOrg}]
                >>= (`shouldSatisfy` isLeft)
        it "署名を改変した封筒を拒否する" do
            (wrapperKeys, recipientKeys) <- setupKeys
            Right (one : _) <-
                wrapKeysForMember wrapperKeys repository own org (Epoch 2) (Id claimed) exchange 1
            acceptKeyEnvelopes
                recipientKeys
                repository
                claimed
                state
                [one {envelopeSignature = tamper (envelopeSignature one)}]
                >>= (`shouldSatisfy` isLeft)
        it "ManageMembershipのない端末が包装した封筒を拒否する" do
            (wrapperKeys, recipientKeys) <- setupKeys
            -- claimed は Bookkeeper。claimed が包装した形にする
            writeKey wrapperKeys repository claimed SigningKey (BA.convert claimedSeed)
                >>= either (fail . show) pure
            writeKey wrapperKeys repository claimed (DataKey 1) (BA.convert (BS.replicate 32 11))
                >>= either (fail . show) pure
            writeKey wrapperKeys repository claimed (EvidenceKey 1) (BA.convert (BS.replicate 32 13))
                >>= either (fail . show) pure
            Right envelopes <-
                wrapKeysForMember wrapperKeys repository claimed org (Epoch 2) (Id claimed) exchange 1
            acceptKeyEnvelopes recipientKeys repository claimed state envelopes
                >>= (`shouldSatisfy` isLeft)
        it "既に違う鍵がある版は上書きしない" do
            (wrapperKeys, recipientKeys) <- setupKeys
            writeKey recipientKeys repository claimed (DataKey 1) (BA.convert (BS.replicate 32 9))
                >>= either (fail . show) pure
            Right envelopes <-
                wrapKeysForMember wrapperKeys repository own org (Epoch 2) (Id claimed) exchange 1
            acceptKeyEnvelopes recipientKeys repository claimed state envelopes
                >>= (`shouldSatisfy` isLeft)
            kept <- readKey recipientKeys repository claimed (DataKey 1)
            fmap (BA.convert) <$> kept `shouldBe` Right (Just (BS.replicate 32 9))
    describe "FR-MEM-004 同期で届いた鍵の取り込み（9.8.3）" do
        it "記録済みの版だけを受け取り、まだ記録のない版は受け取らない" do
            (wrapperKeys, recipientKeys) <- setupKeys
            writeKey wrapperKeys repository own (DataKey 3) (BA.convert (BS.replicate 32 15))
                >>= either (fail . show) pure
            writeKey wrapperKeys repository own (EvidenceKey 3) (BA.convert (BS.replicate 32 16))
                >>= either (fail . show) pure
            envelopes <-
                wrapKeysForMember wrapperKeys repository own org (Epoch 2) (Id claimed) exchange 3
                    >>= either fail pure
            adoptKeys recipientKeys book claimed mempty state envelopes
            readKey recipientKeys repository claimed (DataKey 2) >>= (`shouldSatisfy` isJustBytes)
            readKey recipientKeys repository claimed (DataKey 3) `shouldReturn` Right Nothing
        it "失効した端末が古いEpochを名乗って配った鍵は受け取らない" do
            (wrapperKeys, recipientKeys) <- setupKeys
            envelopes <-
                wrapKeysForMember wrapperKeys repository own org (Epoch 2) (Id claimed) exchange 2
                    >>= either fail pure
            adoptKeys recipientKeys book claimed mempty ownerReplaced envelopes
            readKey recipientKeys repository claimed (DataKey 1) `shouldReturn` Right Nothing
        it "構成員の署名公開鍵を加え、既にある違う鍵は上書きせずに残りを続ける" do
            keys <- memoryKeyStore
            writeKey keys repository claimed (TrustedSigner own 1) (BA.convert (BS.replicate 32 9))
                >>= either (fail . show) pure
            adoptKeys keys book claimed mempty state []
            pinnedOwner <- readKey keys repository claimed (TrustedSigner own 1)
            fmap BA.convert <$> pinnedOwner `shouldBe` Right (Just (BS.replicate 32 9))
            pinnedSelf <- readKey keys repository claimed (TrustedSigner claimed 2)
            fmap BA.convert <$> pinnedSelf `shouldBe` Right (Just (memberSigningKeyBytes signing))
    describe "指紋" do
        it "同じ鍵では同じ、違う鍵では違う" do
            keyFingerprint signing exchange `shouldBe` keyFingerprint signing exchange
            keyFingerprint otherSigning exchange `shouldNotBe` keyFingerprint signing exchange
            T.length (keyFingerprint signing exchange) `shouldBe` 19
    where
        verify proof = verifyPeerProof state org book own Listener claimed exporter proof
        proofAt epoch = proofFor claimedSeed claimed epoch
        proofFor seed peer epoch =
            assured (signPeerProof (BA.convert seed) exporter peer own org book epoch Dialer)
        tamper bytes = BS.init bytes <> BS.singleton (BS.last bytes + 1)
        isLeft = either (const True) (const False)
        isJustBytes = either (const False) (maybe False (const True))


-- | 招待した端末（own、Epoch 1 から）の署名公開鍵として、@seed@ の公開鍵を固定した参加側の置き場。
pinnedInviter :: ByteString -> IO KeyStore
pinnedInviter seed = do
    keys <- memoryKeyStore
    writeKey
        keys
        repository
        claimed
        (TrustedSigner own 1)
        (BA.convert (memberSigningKeyBytes (signingOf seed)))
        >>= either (fail . show) pure
    pure keys


-- | own が署名した、state の構成員の一覧。
signedList :: UTCTime -> JoinedMembership
signedList expiry =
    assured
        (signJoinedMembership (BA.convert ownSeed) org book own (Epoch 1) expiry (findAllMembers state) [])


-- | 参加する claimed がまだ有効な構成員の一覧（own は Owner、claimed は Bookkeeper）。
joiningMembers :: [Member]
joiningMembers =
    [ mkMemberSegment
        (Id own)
        (signingOf ownSeed)
        (exchangeOf (BS.replicate 32 6))
        Owner
        (Epoch 1)
        Nothing
    , mkMemberSegment (Id claimed) signing exchange Bookkeeper (Epoch 2) Nothing
    ]


validUntil, beforeExpiry :: UTCTime
validUntil = posixSecondsToUTCTime 2000000000
beforeExpiry = posixSecondsToUTCTime 1999999999


setupKeys :: IO (KeyStore, KeyStore)
setupKeys = do
    wrapperKeys <- memoryKeyStore
    recipientKeys <- memoryKeyStore
    let
        put keys peer slot bytes =
            writeKey keys repository peer slot (BA.convert bytes) >>= either (fail . show) pure
    put wrapperKeys own SigningKey ownSeed
    put wrapperKeys own (DataKey 1) (BS.replicate 32 11)
    put wrapperKeys own (DataKey 2) (BS.replicate 32 12)
    put wrapperKeys own (EvidenceKey 1) (BS.replicate 32 13)
    put wrapperKeys own (EvidenceKey 2) (BS.replicate 32 14)
    put recipientKeys claimed ExchangeKey claimedExchangeSeed
    pure (wrapperKeys, recipientKeys)


-- 決定的なテスト鍵
own, claimed, stranger, repository, otherRepository :: UUID
own = UUID.fromWords64 0x0196000000007000 0x8000000000000001
claimed = UUID.fromWords64 0x0196000000007000 0x8000000000000002
stranger = UUID.fromWords64 0x0196000000007000 0x8000000000000003
repository = UUID.fromWords64 0x0196000000007000 0x8000000000000004
otherRepository = UUID.fromWords64 0x0196000000007000 0x8000000000000005


org, otherOrg :: OrganizationId
org = Id (UUID.fromWords64 0x0196000000007000 0x8000000000000006)
otherOrg = Id (UUID.fromWords64 0x0196000000007000 0x8000000000000007)


book, otherBook :: BookId
book = Id repository
otherBook = Id otherRepository


inviteId :: InviteId
inviteId = Id (UUID.fromWords64 0x0196000000007000 0x8000000000000008)


exporter, otherExporter :: ByteString
exporter = BS.replicate 32 21
otherExporter = BS.replicate 32 22


ownSeed, claimedSeed, strangerSeed, claimedExchangeSeed :: ByteString
ownSeed = BS.replicate 32 1
claimedSeed = BS.replicate 32 2
strangerSeed = BS.replicate 32 3
claimedExchangeSeed = BS.replicate 32 4


signingOf :: ByteString -> MemberSigningKey
signingOf seed = case Ed.secretKey seed of
    CryptoPassed key' -> assured (mkMemberSigningKey (BA.convert (Ed.toPublic key')))
    CryptoFailed _ -> error "test key"


exchangeOf :: ByteString -> MemberExchangeKey
exchangeOf seed = case X25519.secretKey seed of
    CryptoPassed key' -> assured (mkMemberExchangeKey (BA.convert (X25519.toPublic key')))
    CryptoFailed _ -> error "test key"


signing, otherSigning :: MemberSigningKey
signing = signingOf claimedSeed
otherSigning = signingOf strangerSeed


exchange, otherExchange :: MemberExchangeKey
exchange = exchangeOf claimedExchangeSeed
otherExchange = exchangeOf (BS.replicate 32 5)


secret, otherSecret :: InvitationSecret
secret = assured (mkInvitationSecret (BS.replicate 32 1))
otherSecret = assured (mkInvitationSecret (BS.replicate 32 2))


invite :: InviteCode
invite =
    InviteCode
        org
        book
        inviteId
        secret
        (posixSecondsToUTCTime 2000000000)
        "192.168.1.12:4433"


-- own は Owner（Epoch 1 から）、claimed は Bookkeeper（Epoch 2 から、Epoch 3 で失効）。
-- 現在の Epoch は 3。
state :: MembershipState
state =
    membershipFromSegments
        org
        (assured (mkOrganizationRootKey (BS.replicate 32 7)))
        (Epoch 3)
        2
        [ mkMemberSegment
            (Id own)
            (signingOf ownSeed)
            (exchangeOf (BS.replicate 32 6))
            Owner
            (Epoch 1)
            Nothing
        , mkMemberSegment (Id claimed) signing exchange Bookkeeper (Epoch 2) (Just (Epoch 3))
        ]


-- 'state' の後、own が Epoch 4 で失効し、別の端末が Owner になった。
ownerReplaced :: MembershipState
ownerReplaced =
    membershipFromSegments
        org
        (assured (mkOrganizationRootKey (BS.replicate 32 7)))
        (Epoch 4)
        2
        [ mkMemberSegment
            (Id own)
            (signingOf ownSeed)
            (exchangeOf (BS.replicate 32 6))
            Owner
            (Epoch 1)
            (Just (Epoch 4))
        , mkMemberSegment (Id claimed) signing exchange Bookkeeper (Epoch 2) Nothing
        , mkMemberSegment
            (Id stranger)
            (signingOf (BS.replicate 32 21))
            (exchangeOf (BS.replicate 32 22))
            Owner
            (Epoch 4)
            Nothing
        ]
