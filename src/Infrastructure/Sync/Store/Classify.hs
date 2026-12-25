-- | 隔離したオブジェクトを開き、種類ごとに署名と作者を確かめる。
module Infrastructure.Sync.Store.Classify
    ( Candidate (..)
    , CandidateKind (..)
    , classify
    , classifyKeyEnvelope
    , verifyKeyEnvelope
    , classifyEnvelope
    , unverifiedReason
    , schemaReason
    , classifyTx
    , classifyAttestation
    , membershipOf
    , refusedAuthor
    )
where

import Crypto.Error (CryptoFailable (..))
import Data.Aeson (Value)
import Data.ByteString (ByteString)
import Data.Maybe (isJust, isNothing)
import Data.UUID.Types (UUID)

import Crypto.PubKey.Ed25519 qualified as Ed
import Data.Aeson qualified as Aeson
import Data.Map.Strict qualified as Map
import Data.UUID.Types qualified as UUID

import Domain.Book
import Domain.Book.AuthoredTx (AuthorRefusal (..), judgeAuthor, judgeAuthorship)
import Domain.Membership
    ( Member
    , MembershipState
    , memberSigningKey
    , memberSigningKeyBytes
    , membershipOrganization
    , validAt
    )
import Domain.Shared.Id (Id (..))
import Infrastructure.Codec (TxBody (..), authoredTx, decodeTxBody, isUnsupported)
import Infrastructure.Crypto (verifyBody)
import Infrastructure.Crypto.KeyStore (KeyStore)
import Infrastructure.Crypto.ObjectFailure (ObjectFailure (..))
import Infrastructure.Store.KeyEnvelope
    ( KeyEnvelope (..)
    , decodeKeyEnvelope
    , envelopeBody
    )
import Infrastructure.Store.Layout (readStrict)
import Infrastructure.Store.MergeAttestation (MergeAttestation (..), decodeMergeAttestation)
import Infrastructure.Store.Object (VerifiedObject, verifiedBody, verifiedKind, verifyObject)
import Infrastructure.Store.Tx (StoredBook (..), StoredTx (..), attestedTx, isCanonicalTx)
import Infrastructure.Sync.Store.Quarantine


-- * 昇格


data Candidate = Candidate {
    candidateObject :: UUID
    , candidateBytes :: ByteString
    , candidateKind :: CandidateKind
    }


data CandidateKind
    = CandidateTx StoredTx
    | CandidateKeyEnvelope KeyEnvelope
    | CandidateAttestation
    | CandidateDuplicate
    deriving stock (Eq, Show)


classify
    :: KeyStore
    -> FilePath
    -> UUID
    -> BookId
    -> StoredBook
    -> Quarantined
    -> IO (Either QuarantineReason Candidate)
classify keys root peer book stored q = do
    bytes <- readStrict (quarantinePath root (quarantinedObject q))
    case Aeson.eitherDecodeStrict bytes of
        Right value
            | Right envelope <- decodeKeyEnvelope value ->
                pure (classifyKeyEnvelope stored book q bytes envelope)
        _ -> classifyEnvelope keys peer book stored q bytes


classifyKeyEnvelope
    :: StoredBook
    -> BookId
    -> Quarantined
    -> ByteString
    -> KeyEnvelope
    -> Either QuarantineReason Candidate
classifyKeyEnvelope stored (Id repository) q bytes envelope
    | envelopeRepository envelope /= repository = Left ForeignRepository
    | Just org <- membershipOrganization membership
    , envelopeOrganization envelope /= org =
        Left ForeignRepository
    -- 組織の作成がまだ届いていなければ、包んだ端末を判断できない
    | isNothing (membershipOrganization membership) = Left AwaitingMembership
    | Left refusal <- judgeAuthor membership (envelopeWrapper envelope) (envelopeEpoch envelope) =
        Left (refusedAuthor refusal)
    | any
        (`verifyKeyEnvelope` envelope)
        (validAt (envelopeWrapper envelope) (envelopeEpoch envelope) membership) =
        Right (Candidate (quarantinedObject q) bytes (CandidateKeyEnvelope envelope))
    | otherwise = Left InvalidSignature
    where
        membership = bookMembership (storedState stored)


verifyKeyEnvelope :: Member -> KeyEnvelope -> Bool
verifyKeyEnvelope member envelope = case Ed.publicKey (memberSigningKeyBytes (memberSigningKey member)) of
    CryptoPassed public -> verifyBody public "KeyEnvelope" (envelopeBody envelope) (envelopeSignature envelope) == Right ()
    CryptoFailed _ -> False


classifyEnvelope
    :: KeyStore
    -> UUID
    -> BookId
    -> StoredBook
    -> Quarantined
    -> ByteString
    -> IO (Either QuarantineReason Candidate)
classifyEnvelope keys peer book stored q bytes = do
    decoded <- verifyObject keys peer book (Just (quarantinedObject q)) bytes
    pure case decoded of
        Left failure -> Left (unverifiedReason failure)
        Right v -> case verifiedKind v of
            "Tx" -> classifyTx book stored q bytes v
            "Attestation" -> classifyAttestation stored q bytes (verifiedBody v)
            _ -> Left SchemaViolation


-- | 復号・検証できない理由の、隔離の理由への対応（9.11.6）。鍵の置き場を読めないだけなら、次の検証を待つ。
unverifiedReason :: ObjectFailure -> QuarantineReason
unverifiedReason = \case
    BrokenObject _ -> Malformed
    NewerObject _ -> UnsupportedVersion
    ForeignObject -> ForeignRepository
    KeyNotHeld -> AwaitingKey
    KeyStoreUnreadable -> AwaitingKey
    NotDecryptable _ -> Undecryptable
    NotCanonical _ -> NonCanonical
    SignatureRejected _ -> InvalidSignature


-- | 署名は正しいが形式に合わない body の理由。新しい OWL が書いたものは、更新すれば読める。
schemaReason :: String -> QuarantineReason
schemaReason reason
    | isUnsupported reason = UnsupportedVersion
    | otherwise = SchemaViolation


classifyTx
    :: BookId
    -> StoredBook
    -> Quarantined
    -> ByteString
    -> VerifiedObject
    -> Either QuarantineReason Candidate
classifyTx book stored q bytes v = case decodeTxBody (verifiedBody v) of
    Left reason -> Left (schemaReason reason)
    Right tx
        | txBook (bodyHeader tx) /= book -> Left ForeignRepository
        | not (isCanonicalTx v tx) -> Left NonCanonical
    Right _ -> case attestedTx book (Just (quarantinedObject q)) v of
        Left _ -> Left SchemaViolation
        Right received -> classifyReceived received
    where
        classifyReceived received
            | Just existing <- Map.lookup (txId header) (storedTxs stored)
            , stxDigest existing /= stxDigest received =
                Left EquivocationReason
            | isJust (Map.lookup (txId header) (storedTxs stored)) =
                Right (Candidate (quarantinedObject q) bytes CandidateDuplicate)
            | otherwise = case judgeAuthorship (membershipOf stored) (authoredTx (stxBody received)) of
                Left refusal -> Left (refusedAuthor refusal)
                Right () -> Right (Candidate (quarantinedObject q) bytes (CandidateTx received))
            where
                header = bodyHeader (stxBody received)


classifyAttestation
    :: StoredBook -> Quarantined -> ByteString -> Value -> Either QuarantineReason Candidate
classifyAttestation stored q bytes body =
    case decodeMergeAttestation body of
        Left reason -> Left (schemaReason reason)
        Right a
            | Just (attestedBook a) /= storedBookId stored -> Left ForeignRepository
            | attestingPeer a == UUID.nil -> Left InvalidSignature
            | Left refusal <- judgeAuthor (membershipOf stored) (Id (attestingPeer a)) (attestingEpoch a) ->
                Left (refusedAuthor refusal)
            | contradicts a -> Left SchemaViolation
            | otherwise -> Right (Candidate (quarantinedObject q) bytes CandidateAttestation)
    where
        -- 統合 Tx がまだ届いていなければ、照合は読むとき（'attestationFor'）に行う
        contradicts a =
            maybe False ((/= attestedDigest a) . stxDigest) (Map.lookup (attestedMerge a) (storedTxs stored))


membershipOf :: StoredBook -> MembershipState
membershipOf = bookMembership . storedState


-- | 書いた端末を認められない理由の、隔離の理由への対応。
refusedAuthor :: AuthorRefusal -> QuarantineReason
refusedAuthor = \case
    EpochNotReached -> AwaitingMembership
    NotAMember -> RevokedPeer
    NotPermitted -> Unauthorized
