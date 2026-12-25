-- | Actor のテストに共通の材料。
module Domain.Actor.Fixture
    ( org
    , otherOrg
    , book
    , peerA
    , peerB
    , alice
    , bob
    , carol
    , credOf
    , keyOf
    , newCred
    , evidenceOf
    , secret
    , otherSecret
    , t0
    , hours
    , txDigest
    , proofDigest
    , assertion
    , unverified
    , signedWith
    , proofFor
    , ctxAt
    , withProof
    , approvedBy
    , run
    , runAll
    , plain
    , seeded
    , required
    , withRegistry
    , e4
    , e5
    )
where

import Data.Foldable (foldlM)
import Data.Time.Calendar (fromGregorian)
import Data.Time.Clock (UTCTime (..), addUTCTime)
import Data.Word (Word8)
import Test.Hspec

import Data.ByteString qualified as BS
import Data.Text qualified as T

import Domain.Actor
import Domain.Actor.Assertion (PasskeyAssertion (..))
import Domain.Shared.Digest (Digest, HashPurpose (..), sha256Text)
import Domain.Shared.Epoch (Epoch (..), nextEpoch)
import Support.Fixtures (mkId)


-- 固定の識別子と値 --------------------------------------------------------------

org, otherOrg :: OrganizationId
org = mkId 1
otherOrg = mkId 99


book :: BookId
book = mkId 2


peerA, peerB :: PeerId
peerA = mkId 3
peerB = mkId 4


alice, bob, carol :: ActorId
alice = mkId 10
bob = mkId 11
carol = mkId 12


credOf :: Word8 -> CredentialId
credOf n = maybe (error "fixture credential") id (mkCredentialId (BS.pack [0xC0, n]))


keyOf :: Word8 -> PasskeyPublicKey
keyOf n = maybe (error "fixture key") id (mkPasskeyPublicKey (BS.cons 0x04 (BS.replicate 64 n)))


newCred :: Word8 -> NewCredential
newCred n = NewCredential (credOf n) (keyOf n) "phone"


evidenceOf :: Word8 -> PasskeyEvidence
evidenceOf n = PasskeyEvidence (credOf n) "authData" "clientData" (BS.pack [0x30, n])


secret, otherSecret :: InvitationSecret
secret = maybe (error "fixture secret") id (mkInvitationSecret (BS.replicate 32 0x5A))
otherSecret = maybe (error "fixture secret") id (mkInvitationSecret (BS.replicate 32 0x5B))


t0 :: UTCTime
t0 = UTCTime (fromGregorian 2026 12 11) 36000


hours :: Double -> UTCTime
hours h = addUTCTime (realToFrac (h * 3600)) t0


txDigest :: Epoch -> Digest 'ApprovalPurpose
txDigest (Epoch n) = sha256Text ("tx-" <> T.show n)


proofDigest :: Digest 'CredentialProofPurpose
proofDigest = sha256Text "proof-of-this-tx"


-- | 基盤が検証した、と見なすパスキーの事実。
assertion :: OrganizationId -> Word8 -> Digest p -> PasskeyAssertion p
assertion o n d = PasskeyAssertion o (keyOf n) d True (evidenceOf n)


-- | UV のない事実。
unverified :: PasskeyAssertion p -> PasskeyAssertion p
unverified (PasskeyAssertion o k d _ ev) = PasskeyAssertion o k d False ev


-- | 登録と違う公開鍵で検証した事実。
signedWith :: PasskeyPublicKey -> PasskeyAssertion p -> PasskeyAssertion p
signedWith k (PasskeyAssertion o _ d uv ev) = PasskeyAssertion o k d uv ev


proofFor :: Word8 -> PasskeyAssertion 'CredentialProofPurpose
proofFor n = assertion org n proofDigest


-- 文脈と実行 ------------------------------------------------------------------

ctxAt :: Epoch -> ActorContext
ctxAt e =
    ActorContext {
        ctxBook = book
        , ctxPeer = peerA
        , ctxEpoch = e
        , ctxRecordedAt = t0
        , ctxApproval = Nothing
        , ctxRootSigned = False
        , ctxProofDigest = proofDigest
        , ctxProofs = []
        , ctxDraft = False
        }


withProof :: Word8 -> ActorContext -> ActorContext
withProof n c = c {ctxProofs = [proofFor n]}


-- | 承認を検証して文脈に載せる。検証に失敗したら承認なし。
approvedBy :: ActorRegistry -> ActorId -> Word8 -> ActorContext -> ActorContext
approvedBy reg a n c =
    c {
        ctxApproval =
            either
                (const Nothing)
                Just
                (verifyApproval reg (ctxEpoch c) (txDigest (ctxEpoch c)) a (assertion org n (txDigest (ctxEpoch c))))
        }


run :: ActorContext -> ActorCommand -> ActorRegistry -> Either [ActorError] ActorRegistry
run c cmd reg = foldl' (flip (applyEvent (ctxEpoch c))) reg <$> decide c cmd reg


-- | 一つずつ Epoch を進めて確定する。
runAll
    :: [(ActorRegistry -> ActorContext -> ActorContext, ActorCommand)] -> Either [ActorError] ActorRegistry
runAll = fmap snd . foldlM step (Epoch 0, emptyRegistry org)
    where
        step (e, reg) (prepare, cmd) = (nextEpoch e,) <$> run (prepare reg (ctxAt e)) cmd reg


plain :: ActorRegistry -> ActorContext -> ActorContext
plain _ = id


{- | Epoch 0：alice（Owner）を登録、1：alice の最初のパスキー 1、2：bob（Member）、3：bob の最初のパスキー 2。
Epoch 4 から、alice はパスキー 1、bob はパスキー 2 で承認できる。
-}
seeded :: Either [ActorError] ActorRegistry
seeded =
    runAll
        [ (plain, RegisterActor alice "Alice" Owner)
        , (const (withProof 1), AddCredential alice (newCred 1))
        , (plain, RegisterActor bob "Bob" Member)
        , (const (withProof 2), AddCredential bob (newCred 2))
        ]


-- | seeded に続き、Epoch 4 で方針を 'ApprovalRequired' にした（Epoch 5 から効く）。
required :: Either [ActorError] ActorRegistry
required = do
    reg <- seeded
    run (approvedBy reg alice 1 (ctxAt (Epoch 4))) (ChangeApprovalPolicy ApprovalRequired) reg


withRegistry :: Either [ActorError] ActorRegistry -> (ActorRegistry -> Expectation) -> Expectation
withRegistry built k = either (\es -> expectationFailure ("fixture rejected: " <> show es)) k built


e4, e5 :: Epoch
e4 = Epoch 4
e5 = Epoch 5
