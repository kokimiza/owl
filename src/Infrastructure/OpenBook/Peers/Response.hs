-- | 参加を認めた端末が渡す構成員の一覧と鍵。
module Infrastructure.OpenBook.Peers.Response
    ( PairTerms (..)
    , pairAck
    , proveSelf
    , Exporter'
    , preparePairResponse
    , prepareAsMember
    , joinedMembershipLifetime
    , PairRequest (..)
    , decodePairRequest
    , pairRequest
    )
where

import Control.Monad (unless)
import Data.Aeson (object, (.:), (.=))
import Data.ByteString (ByteString)
import Data.IORef (IORef, readIORef)
import Data.Text (Text)
import Data.Time.Clock (NominalDiffTime, addUTCTime, getCurrentTime)
import Data.UUID.Types (UUID)

import Data.Aeson qualified as Aeson
import Data.Aeson.Types qualified as Aeson
import Data.ByteString.Lazy qualified as LBS

import Domain.Book (BookId)
import Domain.Membership
import Domain.Shared.Epoch (Epoch (..))
import Domain.Shared.Id (Id (..))
import Infrastructure.Codec (Stored (..), canonicalJson, parseStored)
import Infrastructure.Crypto.KeyStore (KeySlot (..), KeyStoreError, readKey, stagedKeyStore)
import Infrastructure.Ipc.Message (Exporter, exporterBytes)
import Infrastructure.Membership
import Infrastructure.OpenBook.Peers.Common
import Infrastructure.OpenBook.Session
import Query.NetworkPulse (ConnRole (..))


-- | 招待の条件：参加を受け付ける帳簿・組織・招待・その秘密・与える役割。秘密はこのプロセスのメモリにだけ置く。
data PairTerms = PairTerms {
    termsBook :: BookId
    , termsOrganization :: OrganizationId
    , termsInvite :: InviteId
    , termsSecret :: InvitationSecret
    , termsRole :: MemberRole
    }


pairAck :: ByteString
pairAck = "owl/pair-ack/1"


-- | 自端末の証明（招待側・参加側の双方で使う）。
proveSelf
    :: KeyStore
    -> UUID
    -> UUID
    -> OrganizationId
    -> BookId
    -> IORef OpenBook
    -> Exporter'
    -> ConnRole
    -> UUID
    -> IO (Maybe ByteString)
proveSelf keys repository peer org book sessionRef exporter connRole claimed = do
    session <- readIORef sessionRef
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
                (membershipEpoch (membershipOf session))
                connRole
        _ -> Nothing


type Exporter' = Exporter


{- | 登録する端末へ渡す値：構成員の一覧と、包装された鍵。まだ何も書かない。
ピンは手元に溜めた鍵の置き場で確かめ（既に違う鍵が登録されていれば失敗）、書く手続きだけを返す。
-}
preparePairResponse
    :: OpenBook
    -> MembershipState
    -- ^ 登録した後の Membership
    -> PairTerms
    -> PeerId
    -> MemberExchangeKey
    -> IO (Either PeerError (IO (Either KeyStoreError ()), [KeyEnvelope], ByteString))
preparePairResponse session membership terms joined exchange = case currentMember (Id (openedPeer session)) membership of
    -- 構成員でなければ、署名する一覧の Epoch を決められない。鍵を包む前に断る（別の Epoch で代わりに署名しない）
    Nothing -> pure (Left PeerInviterNotMember)
    Just inviter -> prepareAsMember session membership terms joined exchange (memberGrantedAt inviter)


-- | 'preparePairResponse' の本体。@inviterEpoch@ は招待した端末が構成員になった Epoch。
prepareAsMember
    :: OpenBook
    -> MembershipState
    -> PairTerms
    -> PeerId
    -> MemberExchangeKey
    -> Epoch
    -> IO (Either PeerError (IO (Either KeyStoreError ()), [KeyEnvelope], ByteString))
prepareAsMember session membership terms joined exchange inviterEpoch = do
    let
        book@(Id repository) = termsBook terms
        org = termsOrganization terms
        members = findAllMembers membership
    wrapped <-
        wrapKeysForMember
            (openedKeys session)
            repository
            (openedPeer session)
            org
            (membershipEpoch membership)
            joined
            exchange
            (membershipDataKeyVersion membership)
    (staged, commitPins) <- stagedKeyStore (openedKeys session)
    pinned <- writeTrustedPins staged repository (openedPeer session) members
    seed <- readKey (openedKeys session) repository (openedPeer session) SigningKey
    now <- getCurrentTime
    let
        -- 参加した端末の複製が自分の登録に追いつくまでの猶予（9.10.3）
        validUntil = addUTCTime joinedMembershipLifetime now
        signedList = case seed of
            Right (Just secret) ->
                signJoinedMembership secret org book (openedPeer session) inviterEpoch validUntil members
            _ -> Nothing
    pure case (wrapped, pinned, signedList) of
        (Right envelopes, Right (), Just signed) -> Right (commitPins, envelopes, encodePairResponse signed envelopes)
        _ -> Left PeerKeyUnavailable


-- | 参加した端末が、構成員の一覧を同期の認証の根拠にできる期間（9.10.3）。
joinedMembershipLifetime :: NominalDiffTime
joinedMembershipLifetime = 7 * 24 * 60 * 60


-- | 参加の要求：招待・名乗る端末・公開鍵・招待の秘密による HMAC・署名鍵を持つことの署名。
data PairRequest = PairRequest {
    requestInvite :: InviteId
    , requestPeer :: PeerId
    , requestSigning :: MemberSigningKey
    , requestExchange :: MemberExchangeKey
    , requestHmac :: ByteString
    , requestPossession :: ByteString
    }


decodePairRequest :: ByteString -> Maybe PairRequest
decodePairRequest bytes = do
    value <- Aeson.decodeStrict bytes
    Aeson.parseMaybe
        ( Aeson.withObject "PairRequest" \o -> do
            format <- o .: "format"
            kind <- o .: "kind"
            unless (format == (1 :: Int) && kind == ("PairRequest" :: Text)) (fail "PairRequest でない")
            PairRequest
                <$> field o "invite"
                <*> field o "peer"
                <*> field o "signing"
                <*> field o "exchange"
                <*> field o "hmac"
                <*> field o "possession"
        )
        value
    where
        field o k = o .: k >>= either fail pure . parseStored


{- | 参加する端末が送る要求（9.10.3 の 3）。招待の秘密による HMAC に加えて、名乗る署名公開鍵の秘密鍵で同じ値に署名する。
署名鍵が読めなければ 'Nothing'。
-}
pairRequest
    :: KeyStore
    -> UUID
    -> InviteCode
    -> MemberSigningKey
    -> MemberExchangeKey
    -> ByteString
    -> IO (Maybe ByteString)
pairRequest keys peer code signing exchange exporter = do
    let
        Id repository = codeBook code
    seed <- readKey keys repository peer SigningKey
    pure do
        secret <- either (const Nothing) id seed
        possession <- signPairPossession secret exporter (codeInvite code) signing exchange
        Just
            ( LBS.toStrict
                ( canonicalJson
                    ( object
                        [ "format" .= (1 :: Int)
                        , "kind" .= ("PairRequest" :: Text)
                        , "invite" .= toStored (codeInvite code)
                        , "peer" .= toStored (Id peer :: PeerId)
                        , "signing" .= toStored signing
                        , "exchange" .= toStored exchange
                        , "hmac" .= toStored (pairingHmac (codeSecret code) exporter (codeInvite code) signing exchange)
                        , "possession" .= toStored possession
                        ]
                    )
                )
            )
