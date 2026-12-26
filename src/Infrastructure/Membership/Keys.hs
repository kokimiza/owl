-- | 端末の鍵の作成と、データ暗号化鍵の受け渡し。
module Infrastructure.Membership.Keys
    ( wrapKeysForMember
    , acceptKeyEnvelopes
    , ensurePeerKeys
    , writeKeyEnvelopes
    , writeTrustedPins
    , adoptKeys
    )
where

import Control.Monad (when)
import Crypto.Error (CryptoFailable (..))
import Data.ByteString (ByteString)
import Data.Foldable (traverse_)
import Data.Set (Set)
import Data.UUID.Types (UUID)
import Data.Word (Word32)

import Crypto.Hash qualified as Hash
import Crypto.PubKey.Curve25519 qualified as X25519
import Crypto.PubKey.Ed25519 qualified as Ed
import Data.ByteArray qualified as BA
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.UUID.Types qualified as UUID

import Domain.Book (BookId)
import Domain.Membership
import Domain.Shared.Epoch (Epoch (..))
import Domain.Shared.Id (Id (..))
import Infrastructure.Codec (canonicalJson)
import Infrastructure.Crypto
    ( KeyPurpose (..)
    , WrapTarget (..)
    , signBody
    , unwrapKey
    , verifyBody
    , wrapKey
    )
import Infrastructure.Crypto.KeyStore (KeySlot (..), KeyStore, readKey, writeKey)
import Infrastructure.Membership.Proof
import Infrastructure.Store.KeyEnvelope
import Infrastructure.Store.Layout (writeDurably)
import Infrastructure.Store.Object (objectPath)


-- | 現在のすべての DEK・EEK の版を、受け取る端末の鍵交換公開鍵で包装する。
wrapKeysForMember
    :: KeyStore
    -> UUID
    -- ^ 帳簿
    -> UUID
    -- ^ 包装する端末（自端末）
    -> OrganizationId
    -> Epoch
    -> PeerId
    -- ^ 受け取る端末
    -> MemberExchangeKey
    -> Word32
    -- ^ 現在の鍵の版
    -> IO (Either String [KeyEnvelope])
wrapKeysForMember keys repository wrapper org epoch recipient exchange current = do
    seed <- readKey keys repository wrapper SigningKey
    case seed of
        Right (Just secret) -> case Ed.secretKey (BA.convert secret :: ByteString) of
            CryptoFailed _ -> pure (Left "署名鍵が不正")
            CryptoPassed signing ->
                case X25519.publicKey (memberExchangeKeyBytes exchange) of
                    CryptoFailed _ -> pure (Left "受け取る端末の鍵交換公開鍵が不正")
                    CryptoPassed recipientPublic -> do
                        wrapped <- traverse (wrapOne signing recipientPublic) targets
                        pure (sequence wrapped)
        _ -> pure (Left "E-CRY-001 KeyStoreUnavailable")
    where
        targets = [(purpose, version) | purpose <- [DEK, EEK], version <- [1 .. current]]
        wrapOne signing recipientPublic (purpose, version) = do
            raw <- readKey keys repository wrapper (slotOf purpose version)
            case raw of
                Right (Just key) -> do
                    wrapped <-
                        wrapKey
                            recipientPublic
                            (WrapTarget repository purpose version (unId recipient))
                            key
                    pure do
                        w <- wrapped
                        let
                            unsigned =
                                KeyEnvelope
                                    repository
                                    org
                                    recipient
                                    purpose
                                    version
                                    (Id wrapper)
                                    epoch
                                    w
                                    ""
                        signature <- signBody signing "KeyEnvelope" (envelopeBody unsigned)
                        pure unsigned {envelopeSignature = signature}
                _ -> pure (Left "包装する鍵がこの端末に登録されていない")
        slotOf = \case DEK -> DataKey; EEK -> EvidenceKey
        unId (Id u) = u


{- | 受け取った 'KeyEnvelope' を検証して開き、自端末の鍵置き場に入れる。
包装した端末が、その Epoch で ManageMembership を持っていたことを確かめる。
既に違う鍵が登録されている版は上書きしない。
-}
acceptKeyEnvelopes
    :: KeyStore
    -> UUID
    -- ^ 帳簿
    -> UUID
    -- ^ 自端末
    -> MembershipState
    -> [KeyEnvelope]
    -> IO (Either String ())
acceptKeyEnvelopes keys repository peer membership =
    openKeyEnvelopes keys repository peer membership \e ->
        findKeyWrapper (envelopeWrapper e) (envelopeEpoch e) membership


-- | @findWrapper@ が認めた端末の署名を確かめて開き、鍵置き場に入れる。
openKeyEnvelopes
    :: KeyStore
    -> UUID
    -> UUID
    -> MembershipState
    -> (KeyEnvelope -> Maybe Member)
    -> [KeyEnvelope]
    -> IO (Either String ())
openKeyEnvelopes keys repository peer membership findWrapper envelopes = do
    exchange <- readKey keys repository peer ExchangeKey
    case exchange of
        Right (Just seed) -> case X25519.secretKey (BA.convert seed :: ByteString) of
            CryptoFailed _ -> pure (Left "鍵交換鍵が不正")
            CryptoPassed secret -> go secret envelopes
        _ -> pure (Left "E-CRY-001 KeyStoreUnavailable")
    where
        go _ [] = pure (Right ())
        go secret (e : rest) = case verifyEnvelope e of
            Left err -> pure (Left err)
            Right () -> case unwrapKey secret (targetOf e) (envelopeWrapped e) of
                Left err -> pure (Left err)
                Right key -> do
                    existing <- readKey keys repository peer (slotOf e)
                    case existing of
                        Right (Just old)
                            | BA.convert old /= (BA.convert key :: ByteString) ->
                                pure (Left "既に違う鍵が登録されている")
                            | otherwise -> go secret rest
                        Right Nothing -> do
                            written <- writeKey keys repository peer (slotOf e) key
                            case written of
                                Right () -> go secret rest
                                Left _ -> pure (Left "E-CRY-001 KeyStoreUnavailable")
                        Left _ -> pure (Left "E-CRY-001 KeyStoreUnavailable")
        verifyEnvelope e = do
            when (envelopeRepository e /= repository) (Left "他の帳簿の KeyEnvelope")
            when (envelopeRecipient e /= Id peer) (Left "他の端末宛ての KeyEnvelope")
            when (membershipOrganization membership /= Just (envelopeOrganization e)) (Left "組織が違う")
            member <-
                maybe (Left "包装した端末が、その Epoch で構成員を管理できない") Right (findWrapper e)
            public <-
                case Ed.publicKey (memberSigningKeyBytes (memberSigningKey member)) of
                    CryptoPassed p -> Right p
                    CryptoFailed _ -> Left "包装した端末の公開鍵が不正"
            verifyBody public "KeyEnvelope" (envelopeBody e) (envelopeSignature e)
        targetOf e =
            WrapTarget repository (envelopePurpose e) (envelopeVersion e) peer
        slotOf e = case envelopePurpose e of
            DEK -> DataKey (envelopeVersion e)
            EEK -> EvidenceKey (envelopeVersion e)


{- | 自端末の署名・鍵交換の鍵がなければ作り、公開鍵を返す（ペアリングの参加側）。
既にある鍵は上書きしない。
-}
ensurePeerKeys
    :: KeyStore -> UUID -> UUID -> IO (Either String (MemberSigningKey, MemberExchangeKey))
ensurePeerKeys keys repository peer = do
    signing <- ensure SigningKey (BA.convert <$> Ed.generateSecretKey)
    exchange <- ensure ExchangeKey (BA.convert <$> X25519.generateSecretKey)
    case (signing, exchange) of
        (Right (), Right ()) ->
            maybe (Left "公開鍵を導けない") Right <$> ownPublicKeys keys repository peer
        (Left e, _) -> pure (Left e)
        (_, Left e) -> pure (Left e)
    where
        ensure :: KeySlot -> IO ByteString -> IO (Either String ())
        ensure slot generate =
            readKey keys repository peer slot >>= \case
                Right (Just _) -> pure (Right ())
                Right Nothing -> do
                    secret <- generate
                    written <- writeKey keys repository peer slot (BA.convert secret)
                    pure case written of
                        Right () -> Right ()
                        Left _ -> Left "E-CRY-001 KeyStoreUnavailable"
                Left _ -> pure (Left "E-CRY-001 KeyStoreUnavailable")


-- | 'KeyEnvelope' を Canonical Store のオブジェクトとして書く。同じ内容は同じ場所に書く。
writeKeyEnvelopes :: FilePath -> [KeyEnvelope] -> IO ()
writeKeyEnvelopes root = traverse_ writeOne
    where
        writeOne envelope = do
            let
                bytes = canonicalJson (encodeKeyEnvelope envelope)
                digest = Hash.hashWith Hash.SHA256 (LBS.toStrict bytes)
                objectId = envelopeObjectId (BA.convert digest)
            writeDurably root False (objectPath root objectId) bytes
        envelopeObjectId digest =
            case UUID.fromByteString (LBS.fromStrict (BS.take 16 digest)) of
                Just u -> u
                Nothing -> UUID.nil


-- | 構成員の署名公開鍵を、登録時の Epoch のピンとして鍵置き場に入れる。
writeTrustedPins :: KeyStore -> UUID -> UUID -> [Member] -> IO (Either String ())
writeTrustedPins keys repository peer members = go members
    where
        go [] = pure (Right ())
        go (member : rest) = do
            let
                Id author = memberPeer member
                Epoch granted = memberGrantedAt member
                slot = TrustedSigner author (fromIntegral granted)
                public = memberSigningKeyBytes (memberSigningKey member)
            existing <- readKey keys repository peer slot
            case existing of
                Right (Just old)
                    | BA.convert old /= public -> pure (Left "既に違う署名公開鍵が登録されている")
                    | otherwise -> go rest
                Right Nothing -> do
                    written <- writeKey keys repository peer slot (BA.convert public)
                    case written of
                        Right () -> go rest
                        Left _ -> pure (Left "E-CRY-001 KeyStoreUnavailable")
                Left _ -> pure (Left "E-CRY-001 KeyStoreUnavailable")


{- | 正本に記録のある構成員の署名公開鍵と、この端末に配られた暗号鍵を、鍵の置き場に加える（9.8.3・9.11.4）。

ペアリングに立ち会わなかった端末は、後から加わった端末の鍵も、更新された暗号鍵も、同期で届いた正本からだけ受け取る。
暗号鍵は、いま ManageMembership を持つ端末か、その版へ進めた記録（@renewals@）を書いた構成員が包装した、記録済みの版だけを受け取る。失効した端末が古い Epoch を名乗って
まだ記録のない版の鍵を配っても、先に入れさせない（既にある鍵は上書きしないので、先に入ったものが残る）。
加えられなかった鍵は、それを使う記録が Quarantine で待つことに表れる。一つの失敗で残りを止めない。
-}
adoptKeys
    :: KeyStore -> BookId -> UUID -> Set (PeerId, Word32) -> MembershipState -> [KeyEnvelope] -> IO ()
adoptKeys keys (Id repository) peer renewals membership envelopes = do
    traverse_ (writeTrustedPins keys repository peer . pure) (findAllMembers membership)
    traverse_
        (openKeyEnvelopes keys repository peer membership trusted . pure)
        (filter addressed envelopes)
    where
        addressed e = envelopeRecipient e == Id peer
        trusted e = findTrustedWrapper renewals (envelopeWrapper e) (envelopeEpoch e) (envelopeVersion e) membership
