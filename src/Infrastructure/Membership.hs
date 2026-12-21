{- | Membership の実行側（設計書 6.22・9.8.3・9.10.2・9.10.3）。

端末の公開鍵の導出、Peer 認証の署名と検証、招待コードの符号化、
新端末への鍵配布（'KeyEnvelope'）を担う。判断そのものは 'Domain.Membership' が行い、
ここでは鍵の読み出しと署名・包装だけを行う。秘密鍵と Exporter の値は記録しない。
-}
module Infrastructure.Membership
    ( founderOf
    , ownPublicKeys
    , peerAuthMessage
    , signPeerProof
    , verifyPeerProof
    , membershipAuthenticator
    , decodePairResponse
    , provisionalMembership
    , saveJoinedMembership
    , InviteCode (..)
    , encodeInviteCode
    , decodeInviteCode
    , keyFingerprint
    , module Infrastructure.Store.KeyEnvelope
    , wrapKeysForMember
    , acceptKeyEnvelopes
    , ensurePeerKeys
    , pairingHmac
    , writeKeyEnvelopes
    , writeTrustedPins
    )
where

import Control.Exception (IOException, try)
import Control.Monad (guard, unless, when)
import Crypto.Error (CryptoFailable (..))
import Data.Aeson (Value (..), (.:))
import Data.ByteArray (ScrubbedBytes)
import Data.ByteArray.Encoding (Base (Base16), convertFromBase, convertToBase)
import Data.ByteString (ByteString)
import Data.Foldable (traverse_)
import Data.Functor ((<&>))
import Data.Maybe (isJust)
import Data.Text (Text)
import Data.Time.Clock (UTCTime)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime, utcTimeToPOSIXSeconds)
import Data.UUID.Types (UUID)
import Data.Word (Word32)
import System.FilePath ((</>))

import Crypto.Hash qualified as Hash
import Crypto.MAC.HMAC qualified as HMAC
import Crypto.PubKey.Curve25519 qualified as X25519
import Crypto.PubKey.Ed25519 qualified as Ed
import Data.Aeson qualified as Aeson
import Data.Aeson.Types qualified as Aeson
import Data.ByteArray qualified as BA
import Data.ByteString qualified as BS
import Data.ByteString.Builder qualified as Builder
import Data.ByteString.Lazy qualified as LBS
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.UUID.Types qualified as UUID

import Domain.Book (BookId, bookMembership)
import Domain.Membership
import Domain.Shared.Epoch (Epoch (..))
import Domain.Shared.Id (Id (..))
import Infrastructure.Codec (canonicalJson, parseStored)
import Infrastructure.Crypto
    ( KeyPurpose (..)
    , WrapTarget (..)
    , signBody
    , unwrapKey
    , verifyBody
    , wrapKey
    )
import Infrastructure.Crypto.KeyStore (KeySlot (..), KeyStore, readKey, writeKey)
import Infrastructure.Engine (Authenticator (..))
import Infrastructure.Ipc.Message (exporterBytes)
import Infrastructure.Store.KeyEnvelope
import Infrastructure.Store.Layout (readStrict, stateDir, writeDurably)
import Infrastructure.Store.Object (objectPath)
import Infrastructure.Store.Tx (StoredBook (..), loadBook)
import Query.NetworkPulse (ConnRole (..))


-- | 鍵置き場の秘密鍵から公開鍵を導く。Root 鍵を持たない端末は 'Nothing'。
founderOf :: KeyStore -> UUID -> UUID -> IO (Maybe OrganizationFounder)
founderOf keys repository peer = do
    root <- publicOf RootKey
    signing <- publicOf SigningKey
    exchange <- exchangePublic
    pure do
        r <- root >>= mkOrganizationRootKey
        s <- signing >>= mkMemberSigningKey
        e <- exchange >>= mkMemberExchangeKey
        pure (OrganizationFounder (Id peer) r s e)
    where
        publicOf slot =
            readKey keys repository peer slot >>= \case
                Right (Just seed) -> case Ed.secretKey (BA.convert seed :: ByteString) of
                    CryptoPassed secret -> pure (Just (BA.convert (Ed.toPublic secret)))
                    CryptoFailed _ -> pure Nothing
                _ -> pure Nothing
        exchangePublic =
            readKey keys repository peer ExchangeKey >>= \case
                Right (Just seed) -> case X25519.secretKey (BA.convert seed :: ByteString) of
                    CryptoPassed secret -> pure (Just (BA.convert (X25519.toPublic secret)))
                    CryptoFailed _ -> pure Nothing
                _ -> pure Nothing


-- | 自端末の署名・鍵交換の公開鍵（ペアリングで相手に渡す）。
ownPublicKeys
    :: KeyStore -> UUID -> UUID -> IO (Maybe (MemberSigningKey, MemberExchangeKey))
ownPublicKeys keys repository peer =
    founderOf keys repository peer >>= \case
        Just founder -> pure (Just (founderSigningKey founder, founderExchangeKey founder))
        Nothing -> do
            -- Root 鍵を持たない端末でも自分の公開鍵は出せる
            signing <- edPublic SigningKey
            exchange <- xPublic
            pure do
                s <- signing >>= mkMemberSigningKey
                e <- exchange >>= mkMemberExchangeKey
                pure (s, e)
    where
        edPublic slot =
            readKey keys repository peer slot >>= \case
                Right (Just seed) -> case Ed.secretKey (BA.convert seed :: ByteString) of
                    CryptoPassed secret -> pure (Just (BA.convert (Ed.toPublic secret)))
                    CryptoFailed _ -> pure Nothing
                _ -> pure Nothing
        xPublic =
            readKey keys repository peer ExchangeKey >>= \case
                Right (Just seed) -> case X25519.secretKey (BA.convert seed :: ByteString) of
                    CryptoPassed secret -> pure (Just (BA.convert (X25519.toPublic secret)))
                    CryptoFailed _ -> pure Nothing
                _ -> pure Nothing


{- | Peer 認証で署名する内容（9.10.2）。Exporter・両端末・組織・帳簿・ALPN・Epoch・
プロトコル版・役割を、長さ付きで並べる。接続ごとに Exporter が違うため使い回せない。
-}
peerAuthMessage
    :: ByteString
    -- ^ Exporter
    -> UUID
    -- ^ 署名する端末
    -> UUID
    -- ^ 相手の端末
    -> OrganizationId
    -> BookId
    -> Epoch
    -> ConnRole
    -> ByteString
peerAuthMessage exporter signer other (Id org) (Id book) (Epoch epoch) role =
    BS.concat
        [ frame "owl/peer-auth/1"
        , frame exporter
        , frame (uuid signer)
        , frame (uuid other)
        , frame (uuid org)
        , frame (uuid book)
        , frame "owl/1"
        , frame (word64 epoch)
        , frame (word32 1)
        , frame (BS.singleton (roleByte role))
        ]
    where
        frame bytes = word32 (fromIntegral (BS.length bytes)) <> bytes
        uuid = LBS.toStrict . UUID.toByteString
        word32 = LBS.toStrict . Builder.toLazyByteString . Builder.word32BE
        word64 = LBS.toStrict . Builder.toLazyByteString . Builder.word64BE . fromIntegral
        roleByte = \case Dialer -> 0; Listener -> 1


-- | 自端末の証明：版・Epoch・署名。署名鍵がなければ 'Nothing'。
signPeerProof
    :: ScrubbedBytes
    -- ^ 署名鍵の種
    -> ByteString
    -> UUID
    -> UUID
    -> OrganizationId
    -> BookId
    -> Epoch
    -> ConnRole
    -> Maybe ByteString
signPeerProof seed exporter signer other org book epoch@(Epoch n) role =
    case Ed.secretKey (BA.convert seed :: ByteString) of
        CryptoFailed _ -> Nothing
        CryptoPassed secret ->
            Just
                ( BS.concat
                    [ BS.singleton 1
                    , LBS.toStrict (Builder.toLazyByteString (Builder.word64BE (fromIntegral n)))
                    , BA.convert
                        (Ed.sign secret (Ed.toPublic secret) (peerAuthMessage exporter signer other org book epoch role))
                    ]
                )


{- | 相手の証明の検証（9.10.2）。登録済みで、その Epoch で有効な端末の署名だけを受け入れる。
未知の Epoch（自分の知る Epoch より新しい）・失効後の Epoch・組織や帳簿の不一致はすべて拒否する。
-}
verifyPeerProof
    :: MembershipState
    -> OrganizationId
    -> BookId
    -> UUID
    -- ^ 自端末
    -> ConnRole
    -- ^ 自端末の役割
    -> UUID
    -- ^ 相手が名乗る端末
    -> ByteString
    -- ^ Exporter
    -> ByteString
    -- ^ 証明
    -> Bool
verifyPeerProof state org book own ownRole claimed exporter proof =
    case parseProof proof of
        Nothing -> False
        Just (epoch, signature) ->
            epoch <= membershipEpoch state
                && case validAt (Id claimed) epoch state of
                    Nothing -> False
                    Just member -> case ( Ed.publicKey (memberSigningKeyBytes (memberSigningKey member))
                                        , Ed.signature signature
                                        ) of
                        (CryptoPassed public, CryptoPassed proof') ->
                            Ed.verify
                                public
                                (peerAuthMessage exporter claimed own org book epoch (opposite ownRole))
                                proof'
                        _ -> False
    where
        opposite = \case Dialer -> Listener; Listener -> Dialer
        parseProof bytes
            | BS.length bytes == 1 + 8 + 64
            , BS.head bytes == 1 =
                Just
                    ( Epoch (foldl' (\acc b -> acc * 256 + fromIntegral b) 0 (BS.unpack (BS.take 8 (BS.drop 1 bytes))))
                    , BS.drop 9 bytes
                    )
            | otherwise = Nothing


{- | Membership に基づく認証。証明のたびに帳簿を読み直す（失効をすぐ反映する）。
組織がなければ証明を出さず、相手も受け入れない。

参加したばかりの端末の複製は、組織の作成や自分の登録（PeerAdded）より前のことがある。
その間は参加のときに検証した構成員の一覧（'saveJoinedMembership'）で証明し、相手を確かめる。
認証できなければ同期できず、同期できなければ複製が追いつかないため。帳簿に自分の登録
（失効したものを含む）が現れたら帳簿だけに拠る。相手の失効は、相手側の帳簿で判定される。
-}
membershipAuthenticator :: KeyStore -> FilePath -> UUID -> Authenticator
membershipAuthenticator keys root peer =
    Authenticator prove verify (\_ -> pure Nothing) (\_ _ -> pure Nothing)
    where
        -- 認証に使う帳簿・組織・Membership
        current = do
            loaded <- loadBook keys root peer
            case loaded of
                Right stored
                    | Just book <- storedBookId stored -> do
                        let
                            membership = bookMembership (storedState stored)
                            recordsSelf = any ((== Id peer) . memberPeer) (findAllMembers membership)
                        if recordsSelf
                            then pure ((book,,membership) <$> membershipOrganization membership)
                            else fmap (\(org, joined) -> (book, org, joined)) <$> loadJoinedMembership root book
                _ -> pure Nothing
        prove exporter role claimed =
            current >>= \case
                Just (book@(Id repository), org, membership)
                    | isJust (currentMember (Id peer) membership) -> do
                        seed <- readKey keys repository peer SigningKey
                        pure case seed of
                            Right (Just secret) ->
                                signPeerProof
                                    secret
                                    (exporterBytes exporter)
                                    peer
                                    claimed
                                    org
                                    book
                                    (membershipEpoch membership)
                                    role
                            _ -> Nothing
                _ -> pure Nothing
        verify exporter role claimed proof =
            current <&> \case
                Just (book, org, membership) ->
                    verifyPeerProof
                        membership
                        org
                        book
                        peer
                        role
                        claimed
                        (exporterBytes exporter)
                        proof
                Nothing -> False


-- | 参加のときに受け取った値（構成員の一覧と包装された鍵）。端末ごとのファイルで、同期しない。
joinedMembershipFile :: FilePath -> FilePath
joinedMembershipFile root = stateDir root </> "joined-membership.json"


-- | 検証を終えた参加の応答を、複製が追いつくまでの認証のために残す。
saveJoinedMembership :: FilePath -> ByteString -> IO ()
saveJoinedMembership root payload = writeDurably root True (joinedMembershipFile root) (LBS.fromStrict payload)


-- | 残した参加の応答から、この帳簿の組織と Membership を作る。なければ・読めなければ・別の帳簿なら 'Nothing'。
loadJoinedMembership :: FilePath -> BookId -> IO (Maybe (OrganizationId, MembershipState))
loadJoinedMembership root book = do
    raw <- try @IOException (readStrict (joinedMembershipFile root))
    pure do
        (org, joinedBook, members, _) <- either (const Nothing) decodePairResponse raw
        guard (joinedBook == book)
        (org,) <$> provisionalMembership org members


{- | 構成員の一覧だけから作る Membership（9.10.3）。Root 鍵の署名は確かめられないので、
包装した端末の権限と署名・参加した端末の登録の確認にだけ使う。
-}
provisionalMembership :: OrganizationId -> [Member] -> Maybe MembershipState
provisionalMembership org members =
    (\root -> membershipFromSegments org root latest 1 members)
        <$> mkOrganizationRootKey (BS.replicate 32 0)
    where
        latest = foldl' max (Epoch 1) (map memberGrantedAt members)


decodePairResponse
    :: ByteString -> Maybe (OrganizationId, BookId, [Member], [KeyEnvelope])
decodePairResponse bytes = do
    value <- Aeson.decodeStrict bytes
    Aeson.parseMaybe
        ( Aeson.withObject "PairResponse" \o -> do
            format <- o .: "format"
            kind <- o .: "kind"
            unless (format == (1 :: Int) && kind == ("PairResponse" :: Text)) (fail "PairResponse でない")
            org <- field o "organization"
            book <- field o "book"
            memberValues <- o .: "members"
            members <- traverse decodeMember memberValues
            envelopeValues <- o .: "envelopes"
            envelopes <- traverse (either fail pure . decodeKeyEnvelope) envelopeValues
            pure (org, book, members, envelopes)
        )
        value
    where
        field o k = o .: k >>= either fail pure . parseStored
        decodeMember = Aeson.withObject "member" \o -> do
            peer <- field o "peer"
            signing <- field o "signing"
            exchange <- field o "exchange"
            role <- field o "role"
            granted <- field o "grantedAt"
            revoked <-
                o .: "revokedAt" >>= \case
                    Null -> pure Nothing
                    v -> Just <$> either fail pure (parseStored v)
            pure (mkMemberSegment peer signing exchange role granted revoked)


-- | 招待コード（9.10.3）：組織・帳簿・招待・秘密・期限・招待した端末のアドレス。
data InviteCode = InviteCode {
    codeOrganization :: OrganizationId
    , codeBook :: BookId
    , codeInvite :: InviteId
    , codeSecret :: InvitationSecret
    , codeExpiresAt :: UTCTime
    , codeAddress :: Text
    }
    deriving stock (Eq, Show)


encodeInviteCode :: InviteCode -> Text
encodeInviteCode code =
    T.intercalate
        "."
        [ "owl-peer-invite/1"
        , UUID.toText (unId (codeOrganization code))
        , UUID.toText (unId (codeBook code))
        , UUID.toText (unId (codeInvite code))
        , hex (invitationSecretBytes (codeSecret code))
        , T.show (floor (utcTimeToPOSIXSeconds (codeExpiresAt code)) :: Integer)
        , codeAddress code
        ]
    where
        unId (Id u) = u
        hex = TE.decodeUtf8 . convertToBase Base16


decodeInviteCode :: Text -> Maybe InviteCode
decodeInviteCode text = case T.splitOn "." text of
    ("owl-peer-invite/1" : org : book : invite : secret : expiry : rest)
        | not (null rest) -> do
            org' <- Id <$> UUID.fromText org
            book' <- Id <$> UUID.fromText book
            invite' <- Id <$> UUID.fromText invite
            secret' <- either (const Nothing) mkInvitationSecret (convertFromBase Base16 (TE.encodeUtf8 secret))
            expiry' <- readInteger expiry
            guard (expiry' > 0)
            pure
                ( InviteCode
                    org'
                    book'
                    invite'
                    secret'
                    (posixSecondsToUTCTime (fromIntegral expiry'))
                    (T.intercalate "." rest)
                )
    _ -> Nothing
    where
        readInteger :: Text -> Maybe Integer
        readInteger t = case reads (T.unpack t) of
            [(n, "")] -> Just n
            _ -> Nothing


-- | 公開鍵の指紋（ペアリングの承認で両端末に同じものを表示する。9.10.3）。
keyFingerprint :: MemberSigningKey -> MemberExchangeKey -> Text
keyFingerprint signing exchange =
    T.intercalate
        "-"
        [T.take 4 (T.drop (4 * i) digest) | i <- [0 .. 3]]
    where
        digest =
            TE.decodeUtf8
                ( convertToBase
                    Base16
                    ( BA.convert
                        ( Hash.hashWith
                            Hash.SHA256
                            ("owl/peer-fingerprint/1" <> memberSigningKeyBytes signing <> memberExchangeKeyBytes exchange)
                        )
                        :: ByteString
                    )
                )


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
acceptKeyEnvelopes keys repository peer membership envelopes = do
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
                maybe (Left "包装した端末がその Epoch で有効でない") Right $
                    validAt (envelopeWrapper e) (envelopeEpoch e) membership
            unless
                (hasPermissionAt (envelopeWrapper e) ManageMembership (envelopeEpoch e) membership)
                (Left "包装した端末に ManageMembership がない")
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


-- | ペアリングの招待の秘密による認証値（9.10.3）。秘密そのものは送らない。
pairingHmac
    :: InvitationSecret
    -> ByteString
    -- ^ Exporter
    -> InviteId
    -> MemberSigningKey
    -> MemberExchangeKey
    -> ByteString
pairingHmac secret exporter (Id invite) signing exchange =
    BA.convert
        ( HMAC.hmac
            (invitationSecretBytes secret)
            ( BS.concat
                [ "owl/pair/1"
                , exporter
                , LBS.toStrict (UUID.toByteString invite)
                , memberSigningKeyBytes signing
                , memberExchangeKeyBytes exchange
                ]
            )
            :: HMAC.HMAC Hash.SHA256
        )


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
