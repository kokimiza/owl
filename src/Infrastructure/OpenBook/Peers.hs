{- | 端末の登録・失効・ペアリングの実行（設計書 6.22・9.8.3・9.8.4・9.10.3）。

判断は 'Domain.Membership' とアプリケーション層のユースケースが行い、ここでは
鍵の包装・配布、hushway との認証の仲立ち、復旧コードによる鍵の更新を組み合わせる。
招待の秘密は招待したプロセスのメモリにだけ置き、記録しない。
-}
module Infrastructure.OpenBook.Peers
    ( PeerError (..)
    , ensureOrganization
    , peerMembers
    , inviteAndWait
    , issueInvite
    , PairTerms (..)
    , admitJoiner
    , PendingJoin
    , pendingResponse
    , commitJoin
    , pairRequest
    , joinWithInvite
    , acceptPairResponse
    , changePeerRole
    , revokeWithRotation
    , rotateWithDistribution
    , recoverOwnership
    , InviteCode (..)
    , decodeInviteCode
    , encodeInviteCode
    , parsePeerAddress
    )
where

import Control.Concurrent (threadDelay)
import Control.Concurrent.MVar (MVar, newEmptyMVar, takeMVar, tryPutMVar)
import Control.Monad (unless, void, when)
import Control.Monad.Except (ExceptT (..), runExceptT, throwError, withExceptT)
import Control.Monad.IO.Class (liftIO)
import Crypto.Error (CryptoFailable (..))
import Crypto.Random (getRandomBytes)
import Data.Aeson (object, (.:), (.=))
import Data.ByteString (ByteString)
import Data.Foldable (sequenceA_, traverse_)
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.Maybe (isJust, isNothing)
import Data.Text (Text)
import Data.Time.Clock (NominalDiffTime, UTCTime, addUTCTime, diffUTCTime, getCurrentTime)
import Data.UUID.Types (UUID)
import Data.Word (Word32)
import System.Timeout (timeout)

import Crypto.PubKey.Ed25519 qualified as Ed
import Data.Aeson qualified as Aeson
import Data.Aeson.Types qualified as Aeson
import Data.ByteArray qualified as BA
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS

import Application.Command.Env (CommandEnv, Committed (..))
import Application.Command.Error (AppError (..))
import Application.Command.Membership.AddPeer (addPeer)
import Application.Command.Membership.CreateOrganization (createOrganization)
import Application.Command.Membership.InvitePeer (invitePeer)
import Application.Command.Membership.RecordDataKeyRotation (recordDataKeyRotation)
import Application.Command.Membership.RecordInvitationFailure (recordInvitationFailure)
import Application.Command.Membership.RecoverOwner (recoverOwner)
import Application.Command.Membership.RevokePeer (revokePeer)
import Application.Port.Membership.AddPeer (AddPeerRequest (..))
import Application.Port.Membership.ChangePeerRole (ChangePeerRoleRequest (..))
import Application.Port.Membership.InvitePeer
    ( InvitePeerRequest (..)
    , InvitePeerResponse (..)
    )
import Application.Port.Membership.RecordDataKeyRotation (RecordDataKeyRotationRequest (..))
import Application.Port.Membership.RecordInvitationFailure (RecordInvitationFailureRequest (..))
import Application.Port.Membership.RecoverOwner (RecoverOwnerRequest (..))
import Application.Port.Membership.RevokePeer (RevokePeerRequest (..))
import Domain.Book (BookError (..), BookId, BookState, bookMembership)
import Domain.Membership
import Domain.Shared.Actor (declaredUser)
import Domain.Shared.Epoch (Epoch (..))
import Domain.Shared.Id (Id (..))
import Domain.Shared.Reason (Reason)
import Infrastructure.Codec (Stored (..), canonicalJson, parseStored)
import Infrastructure.Crypto.KeyStore (KeySlot (..), KeyStoreError, readKey, stagedKeyStore)
import Infrastructure.Crypto.Recovery (verifyRecoveryPackage)
import Infrastructure.Engine
    ( Authenticator (..)
    , EngineConfig (..)
    , EngineEvents (..)
    , noSync
    , withEngine
    )
import Infrastructure.Ipc.Message (Address, Exporter, exporterBytes, parseAddress, unspecifiedFor)
import Infrastructure.Membership
import Infrastructure.OpenBook.Session
import Infrastructure.PairingLog (PairingFailure (..), logPairingFailure)
import Infrastructure.Store.Identity (loadIdentity)
import Infrastructure.Store.Initialize (recoveryFile)
import Infrastructure.Store.Layout (readStrict)
import Infrastructure.Store.Tx (StoredBook (..), loadBook)
import Query.NetworkPulse (ConnRole (..), Telemetry (..))

import Application.Command.Membership.ChangePeerRole qualified as ChangeRoleCmd
import Application.Port.Membership.ChangePeerRole qualified as ChangePeerRolePort


-- | 端末の操作の失敗。表示文面はプレゼンテーション層が決める。
data PeerError
    = PeerNoBook
    | PeerNoOrganization
    | PeerBookMismatch
    | PeerAlreadyJoined
    | PeerFailure Failure
    | PeerStore StoreError
    | PeerPairingFailed
    | PeerInviteExpired
    | PeerRecoveryCodeMismatch
    | PeerKeyUnavailable
    | -- | この端末が組織の現在の構成員でない（構成員の一覧に署名できない）
      PeerInviterNotMember
    deriving stock (Eq, Show)


membershipOf :: OpenBook -> MembershipState
membershipOf = bookMembership . openedState


-- | 組織がなければ、Root 鍵を持つこの端末を最初の Owner として組織を作る。
ensureOrganization :: OpenBook -> IO (Either PeerError OpenBook)
ensureOrganization session
    | isNothing (openedRepository session) = pure (Left PeerNoBook)
    | isJust (membershipOrganization (membershipOf session)) = pure (Right session)
    | otherwise =
        runUseCase session createOrganization >>= \case
            Right (session', _) -> pure (Right session')
            Left (Refused (Rejected [FounderUnavailable])) -> pure (Left PeerNoOrganization)
            Left failure -> pure (Left (PeerFailure failure))


{- | すべての登録期間（失効済みを含む）と現在の Epoch。
| アドレス（ホスト:ポート）を読む。
-}
parsePeerAddress :: Text -> Maybe Address
parsePeerAddress = parseAddress


peerMembers :: OpenBook -> (Maybe OrganizationId, Epoch, [Member])
peerMembers session =
    ( membershipOrganization membership
    , membershipEpoch membership
    , findAllMembers membership
    )
    where
        membership = membershipOf session


-- | ユースケースを実行し、失敗を 'PeerError' に寄せる。
useCase
    :: OpenBook
    -> (CommandEnv -> BookState -> Either AppError (Committed r))
    -> IO (Either PeerError (OpenBook, r))
useCase session action =
    runUseCase session action >>= \case
        Right done -> pure (Right done)
        Left failure -> pure (Left (PeerFailure failure))


{- | 招待を発行し、新しい端末が参加するまで待ち受ける（9.10.3）。

招待コードは @showCode@ で表示し、参加する端末の公開鍵の指紋は @approve@ で承認を受ける。
承認しなければ登録しない。招待の期限が過ぎれば終わる。
-}
inviteAndWait
    :: FilePath
    -- ^ hushway の実行ファイル
    -> OpenBook
    -> Address
    -- ^ 待ち受けるアドレス
    -> Text
    -- ^ 招待コードに書く、この端末のアドレス
    -> MemberRole
    -> (Text -> IO ())
    -- ^ 招待コードの表示
    -> (Text -> IO Bool)
    -- ^ 指紋の承認
    -> IO (Either PeerError (OpenBook, PeerId))
inviteAndWait exe session0 listen address role showCode approve = do
    issued <- issueInvite session0 address role
    case issued of
        Left e -> pure (Left e)
        Right (session, terms, code) -> do
            showCode (encodeInviteCode code)
            waitForJoin exe session terms (codeExpiresAt code) listen approve


-- | 招待の条件：参加を受け付ける帳簿・組織・招待・その秘密・与える役割。秘密はこのプロセスのメモリにだけ置く。
data PairTerms = PairTerms {
    termsBook :: BookId
    , termsOrganization :: OrganizationId
    , termsInvite :: InviteId
    , termsSecret :: InvitationSecret
    , termsRole :: MemberRole
    }


-- | 招待を記録し（PeerInvited）、招待コードを作る。組織がなければ先に作る。
issueInvite
    :: OpenBook -> Text -> MemberRole -> IO (Either PeerError (OpenBook, PairTerms, InviteCode))
issueInvite session0 address role = runExceptT do
    session <- ExceptT (ensureOrganization session0)
    (book, org) <- case (openedRepository session, membershipOrganization (membershipOf session)) of
        (Just book, Just org) -> pure (book, org)
        _ -> throwError PeerNoOrganization
    secretBytes <- liftIO (getRandomBytes 32)
    secret <- maybe (throwError PeerKeyUnavailable) pure (mkInvitationSecret secretBytes)
    now <- liftIO getCurrentTime
    let
        expires = addUTCTime (15 * 60) now
    (session', response) <-
        ExceptT
            ( useCase
                session
                (\env state -> invitePeer env state (InvitePeerRequest expires (hashInvitationSecret secret)))
            )
    let
        invite = responseInvite response
    pure
        (session', PairTerms book org invite secret role, InviteCode org book invite secret expires address)


waitForJoin
    :: FilePath
    -> OpenBook
    -> PairTerms
    -> UTCTime
    -> Address
    -> (Text -> IO Bool)
    -> IO (Either PeerError (OpenBook, PeerId))
waitForJoin exe session terms expires listen approve = do
    sessionRef <- newIORef session
    pendingRef <- newIORef Nothing
    done <- newEmptyMVar
    let
        keys = openedKeys session
        peer = openedPeer session
        book@(Id repository) = termsBook terms
        authenticator =
            Authenticator {
                authProve = \exporter connRole claimed ->
                    proveSelf keys repository peer (termsOrganization terms) book sessionRef exporter connRole claimed
                , authVerify = \exporter _connRole claimed proof ->
                    verifyJoiner sessionRef pendingRef done terms approve (exporterBytes exporter) claimed proof
                , authPair = \_ -> fmap pendingResponse <$> readIORef pendingRef
                , -- 参加した端末が検証を終えて参加を確定したと知らせてから、こちらも書き込む（9.10.3）
                  authPaired = \_ payload -> do
                    when (payload == pairAck) do
                        pending <- readIORef pendingRef
                        committed <- maybe (pure (Left PeerPairingFailed)) commitJoin pending
                        void (tryPutMVar done committed)
                    pure Nothing
                }
        config = EngineConfig exe peer listen [] authenticator BS.empty noSync
        events =
            EngineEvents
                ( \case
                    Closed _ -> void (tryPutMVar done (Left PeerPairingFailed))
                    AuthRejected _ _ -> void (tryPutMVar done (Left PeerPairingFailed))
                    _ -> pure ()
                )
                (\_ -> void (tryPutMVar done (Left PeerPairingFailed)))
    now <- getCurrentTime
    let
        remaining = max 1 (ceiling (diffUTCTime expires now) + 30) :: Int
    result <-
        timeout (remaining * 1000000) $
            withEngine config events \_engine -> takeMVar done
    case result of
        Nothing -> pure (Left PeerInviteExpired)
        Just (Left e) -> pure (Left e)
        Just (Right session') ->
            case findInvite (termsInvite terms) (membershipOf session') of
                Just found
                    | InviteUsed joined <- inviteOutcome found ->
                        pure (Right (session', joined))
                _ -> pure (Left PeerPairingFailed)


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


-- | 参加の要求を確かめる。通らなければ理由をログに残し、試行の失敗として数える理由なら帳簿に記録する。
verifyJoiner
    :: IORef OpenBook
    -> IORef (Maybe PendingJoin)
    -> MVar (Either PeerError OpenBook)
    -> PairTerms
    -> (Text -> IO Bool)
    -> ByteString
    -> UUID
    -> ByteString
    -> IO Bool
verifyJoiner sessionRef pendingRef done terms approve exporter claimed proof = do
    session <- readIORef sessionRef
    admitted <- admitJoiner session terms approve exporter claimed proof
    case admitted of
        Right pending -> do
            writeIORef pendingRef (Just pending)
            pure True
        Left (reason, ended) -> do
            -- 理由はログにだけ残す（9.10.3）。相手と帳簿には区別を渡さない
            logPairingFailure (openedRoot session) (termsInvite terms) reason
            when (reason `elem` countedFailures) do
                recorded <-
                    useCase
                        session
                        ( \env state ->
                            recordInvitationFailure env state (RecordInvitationFailureRequest (termsInvite terms))
                        )
                either (const (pure ())) (writeIORef sessionRef . fst) recorded
            traverse_ (void . tryPutMVar done . Left) ended
            pure False
    where
        -- 招待コードを知らない・合わない試行。同じ招待で 5 回続けば招待を無効にする
        countedFailures = [MalformedPairRequest, InviteMismatch, PeerMismatch, HmacMismatch, PossessionMismatch]


{- | 検証と承認を終え、まだ何も書いていない参加（9.10.3）。

招待した端末は、参加の要求の検証（HMAC・署名鍵を持つことの署名）と指紋の承認を終えても、まだ書き込まない。
PeerAdded の Tx・KeyEnvelope・ピンは手元に用意するだけで、参加した端末が招待した端末の証明と構成員の一覧を
確かめ、鍵で複製を開いて参加を確定したと知らせてから 'commitJoin' で書く（参加する端末と同じ形：検証を副作用の前に置く）。
参加する端末へ渡す値（'pendingResponse'）は、署名した構成員の一覧と包装した鍵。
-}
data PendingJoin = PendingJoin {
    pendingResponse :: ByteString
    , pendingCommit :: IO (Either PeerError OpenBook)
    }


{- | 用意した参加を書き込む：ピン（鍵の置き場）→ PeerAdded の Tx → KeyEnvelope の順。

途中で止まったときに残るもの：ピンだけが書けて Tx が書けなければ、帳簿に登録のない端末の署名公開鍵が残るが、
構成員でない端末の記録は帳簿の Membership で拒むので受け入れない。同じ鍵で招待からやり直せば同じ値を書き直す。
Tx の後で KeyEnvelope が書けなければ、参加した端末は鍵を既に受け取っており、正本の KeyEnvelope は
鍵の配布（'distributeEnvelopes'）で書き直せる。
-}
commitJoin :: PendingJoin -> IO (Either PeerError OpenBook)
commitJoin = pendingCommit


-- | 参加の要求を確かめ、書き込む前の参加を用意する。失敗は理由と、招待そのものを終えるかどうか。
admitJoiner
    :: OpenBook
    -> PairTerms
    -> (Text -> IO Bool)
    -> ByteString
    -- ^ Exporter
    -> UUID
    -- ^ 接続で名乗った端末
    -> ByteString
    -> IO (Either (PairingFailure, Maybe PeerError) PendingJoin)
admitJoiner session terms approve exporter claimed proof = runExceptT do
    request <- maybe (refuse MalformedPairRequest) pure (decodePairRequest proof)
    let
        invite = termsInvite terms
        secret = termsSecret terms
        signing = requestSigning request
        exchange = requestExchange request
    unless (requestInvite request == invite) (refuse InviteMismatch)
    unless (requestPeer request == Id claimed) (refuse PeerMismatch)
    unless
        (BA.constEq (requestHmac request) (pairingHmac secret exporter invite signing exchange))
        (refuse HmacMismatch)
    unless
        (verifyPairPossession exporter invite signing exchange (requestPossession request))
        (refuse PossessionMismatch)
    approved <- liftIO (approve (keyFingerprint signing exchange))
    unless approved (refuse FingerprintDeclined)
    committed <-
        withExceptT
            (\failure -> (RegistrationRefused, Just (PeerFailure failure)))
            ( ExceptT
                ( prepareUseCase
                    session
                    ( \env state ->
                        addPeer env state (AddPeerRequest invite secret (Id claimed) signing exchange (termsRole terms))
                    )
                )
            )
    (pins, envelopes, response) <-
        withExceptT
            (\e -> (ResponseUnprepared, Just e))
            ( ExceptT
                (preparePairResponse session (bookMembership (committedState committed)) terms (Id claimed) exchange)
            )
    pure
        PendingJoin {
            pendingResponse = response
            , pendingCommit = runExceptT do
                ExceptT (either (const (Left PeerKeyUnavailable)) Right <$> pins)
                (saved, _) <- ExceptT (either (Left . PeerFailure) Right <$> saveCommitted session committed)
                liftIO (writeKeyEnvelopes (openedRoot session) envelopes)
                pure saved
            }
    where
        refuse reason = throwError (reason, Nothing)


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


{- | 招待コードで参加する（9.10.3）。帳簿の複製がこの端末にあることが前提で、
包装された鍵を開いて帳簿が読め、自分が構成員であることを確かめてから成功とする。
-}
joinWithInvite
    :: FilePath
    -> KeyStore
    -> UUID
    -- ^ 自端末
    -> FilePath
    -- ^ 帳簿の複製
    -> InviteCode
    -> (Text -> IO ())
    -- ^ 自端末の公開鍵の指紋の表示
    -> IO (Either PeerError Epoch)
joinWithInvite exe keys peer root code showFingerprint = do
    identity <- loadIdentity root
    case identity of
        Left e -> pure (Left (PeerStore e))
        Right Nothing -> pure (Left PeerNoBook)
        Right (Just book@(Id repository))
            | book /= codeBook code -> pure (Left PeerBookMismatch)
            | otherwise -> do
                now <- getCurrentTime
                if now >= codeExpiresAt code
                    then pure (Left PeerInviteExpired)
                    else case parseAddress (codeAddress code) of
                        Nothing -> pure (Left PeerPairingFailed)
                        Just address -> do
                            ensured <- ensurePeerKeys keys repository peer
                            case ensured of
                                Left _ -> pure (Left PeerKeyUnavailable)
                                Right (signing, exchange) -> do
                                    showFingerprint (keyFingerprint signing exchange)
                                    dialJoin exe keys peer root book address signing exchange code


dialJoin
    :: FilePath
    -> KeyStore
    -> UUID
    -> FilePath
    -> BookId
    -> Address
    -> MemberSigningKey
    -> MemberExchangeKey
    -> InviteCode
    -> IO (Either PeerError Epoch)
dialJoin exe keys peer root book address signing exchange code = do
    done <- newEmptyMVar
    let
        authenticator =
            Authenticator {
                authProve = \exporter _connRole _claimed ->
                    pairRequest keys peer code signing exchange (exporterBytes exporter)
                , authVerify = verifyInviter keys peer root code
                , authPair = \_ -> pure Nothing
                , authPaired = \claimed payload -> do
                    accepted <- acceptPairResponse keys peer root book code claimed payload
                    _ <- tryPutMVar done accepted
                    pure (either (const Nothing) (const (Just pairAck)) accepted)
                }
        -- 招待した端末と同じ種類（IPv4・IPv6）のアドレスで待ち受ける
        listen = unspecifiedFor address
        config = EngineConfig exe peer listen [address] authenticator BS.empty noSync
        events =
            EngineEvents
                ( \case
                    Closed _ -> void (tryPutMVar done (Left PeerPairingFailed))
                    AuthRejected _ _ -> void (tryPutMVar done (Left PeerPairingFailed))
                    _ -> pure ()
                )
                (\_ -> void (tryPutMVar done (Left PeerPairingFailed)))
    now <- getCurrentTime
    let
        remaining = max 10 (ceiling (diffUTCTime (codeExpiresAt code) now) + 30) :: Int
    result <-
        timeout (remaining * 1000000) $
            withEngine config events \_engine -> do
                outcome <- takeMVar done
                -- 受け取りの知らせが届くまで少し待つ
                threadDelay 1000000
                pure outcome
    pure (maybe (Left PeerInviteExpired) id result)


{- | 招待した端末の証明。帳簿の複製が読めて構成員が分かれば署名を確かめる。
読めなければ、受け取った鍵で帳簿が読めること自体を後で確かめる（'acceptPairResponse'）。
-}
verifyInviter
    :: KeyStore
    -> UUID
    -> FilePath
    -> InviteCode
    -> Exporter'
    -> ConnRole
    -> UUID
    -> ByteString
    -> IO Bool
verifyInviter keys peer root code exporter connRole claimed proof = do
    loaded <- loadBook keys root peer
    pure case loaded of
        Right stored
            | Just book <- storedBookId stored
            , membershipOrganization membership == Just (codeOrganization code)
            , isJust (currentMember (Id claimed) membership) ->
                verifyPeerProof
                    membership
                    (codeOrganization code)
                    book
                    peer
                    connRole
                    claimed
                    (exporterBytes exporter)
                    proof
            where
                membership = bookMembership (storedState stored)
        _ -> True


-- | 受け取った構成員の一覧と包装された鍵を確かめ、帳簿が読めることを確かめる。
acceptPairResponse
    :: KeyStore
    -> UUID
    -> FilePath
    -> BookId
    -> InviteCode
    -> UUID
    -> ByteString
    -> IO (Either PeerError Epoch)
acceptPairResponse keys peer root book@(Id repository) code claimed payload = do
    now <- getCurrentTime
    -- 検証を終えるまで、鍵の置き場への書込は手元に溜める（9.10.3：検証を副作用の前に置く）
    (staged, commit) <- stagedKeyStore keys
    runExceptT do
        (joined, envelopes) <- maybe refused pure (decodePairResponse payload)
        let
            org = joinedOrganization joined
            members = joinedMembers joined
        unless
            ( org == codeOrganization code
                && joinedBook joined == book
                && joinedInviter joined == claimed
                && now < joinedValidUntil joined
            )
            refused
        -- 構成員の一覧だけから作った Membership で、包装した端末の権限と署名・自分の登録を確かめる
        provisional <- maybe refused pure (provisionalMembership org members)
        inviter <- maybe refused pure (currentMember (Id claimed) provisional)
        unless
            ( memberGrantedAt inviter == joinedInviterEpoch joined
                && verifyJoinedMembership (memberSigningKeyBytes (memberSigningKey inviter)) joined
                && hasPermissionAt (Id claimed) ManageMembership (membershipEpoch provisional) provisional
                && isJust (currentMember (Id peer) provisional)
            )
            refused
        ExceptT
            (either (const (Left PeerPairingFailed)) Right <$> writeTrustedPins staged repository peer members)
        ExceptT
            ( either (const (Left PeerPairingFailed)) Right
                <$> acceptKeyEnvelopes staged repository peer provisional envelopes
            )
        -- 手元の複製は組織の作成・PeerAdded より前のことがある。受け取った鍵で読めることと、組織が食い違わないことを確かめる
        stored <- ExceptT (either (const (Left PeerPairingFailed)) Right <$> loadBook staged root peer)
        unless (all (== org) (membershipOrganization (bookMembership (storedState stored)))) refused
        -- 確定：鍵の置き場への書込（同じ値の書き直しなので、途中で失敗しても参加をやり直せば揃う）、
        -- KeyEnvelope、複製が追いつくまでの同期の認証の根拠となる一覧（9.10.2）
        ExceptT (either (const (Left PeerKeyUnavailable)) Right <$> commit)
        liftIO do
            writeKeyEnvelopes root envelopes
            saveJoinedMembership root joined
        pure (membershipEpoch provisional)
    where
        refused :: ExceptT PeerError IO a
        refused = throwError PeerPairingFailed


changePeerRole :: OpenBook -> PeerId -> MemberRole -> IO (Either PeerError (OpenBook, Epoch))
changePeerRole session peer role = do
    ensured <- ensureOrganization session
    case ensured of
        Left e -> pure (Left e)
        Right session' ->
            fmap (fmap responseEpoch')
                <$> useCase
                    session'
                    (\env state -> ChangeRoleCmd.changePeerRole env state (ChangePeerRoleRequest peer role))
    where
        responseEpoch' = ChangePeerRolePort.responseEpoch


{- | 端末を失効させ、鍵を更新して残りの端末へ配る（9.8.4）。
復旧コードが正しいことを先に確かめる。失効後の記録は新しい版の鍵で暗号化される。
-}
revokeWithRotation
    :: OpenBook -> PeerId -> Reason -> RecoveryCode -> IO (Either PeerError (OpenBook, Epoch))
revokeWithRotation session0 target reason code = do
    ensured <- ensureOrganization session0
    case ensured of
        Left e -> pure (Left e)
        Right session -> case openedRepository session of
            Nothing -> pure (Left PeerNoBook)
            Just (Id repository) -> do
                package <- readStrict (recoveryFile (openedRoot session))
                verified <-
                    verifyRecoveryPackage (openedKeys session) repository (openedPeer session) code package
                if not verified
                    then pure (Left PeerRecoveryCodeMismatch)
                    else do
                        let
                            newVersion = membershipDataKeyVersion (membershipOf session) + 1
                        revoked <-
                            useCase
                                session
                                ( \env state ->
                                    revokePeer
                                        env
                                        state
                                        (RevokePeerRequest target reason newVersion)
                                )
                        case revoked of
                            Left e -> pure (Left e)
                            Right (session', _) -> do
                                rotated <-
                                    rotateBookKeys
                                        (openedKeys session')
                                        (openedRoot session')
                                        (openedPeer session')
                                        code
                                case rotated of
                                    Left e -> pure (Left (PeerStore e))
                                    Right version
                                        | version /= newVersion -> pure (Left PeerKeyUnavailable)
                                        | otherwise -> do
                                            distributed <- distributeEnvelopes session'
                                            case distributed of
                                                Left e -> pure (Left e)
                                                Right () ->
                                                    pure
                                                        ( Right
                                                            ( session'
                                                            , membershipEpoch (membershipOf session')
                                                            )
                                                        )


-- | 鍵を更新し、記録して、他の構成員へ新しい版を配る（9.8.4）。
rotateWithDistribution
    :: OpenBook -> RecoveryCode -> IO (Either PeerError (OpenBook, Word32))
rotateWithDistribution session0 code = do
    ensured <- ensureOrganization session0
    case ensured of
        Left e -> pure (Left e)
        Right session -> do
            rotated <-
                rotateBookKeys (openedKeys session) (openedRoot session) (openedPeer session) code
            case rotated of
                Left e -> pure (Left (PeerStore e))
                Right version -> do
                    reopened <-
                        reopenBook session
                    case reopened of
                        Left e -> pure (Left (PeerStore e))
                        Right session' -> do
                            recorded <-
                                useCase
                                    session'
                                    ( \env state ->
                                        recordDataKeyRotation
                                            env
                                            state
                                            (RecordDataKeyRotationRequest version)
                                    )
                            case recorded of
                                Left e -> pure (Left e)
                                Right (session'', _) -> do
                                    distributed <- distributeEnvelopes session''
                                    pure ((session'', version) <$ distributed)


-- | 現在の構成員（自端末以外）へ、すべての版の鍵を包装して正本に置く。
distributeEnvelopes :: OpenBook -> IO (Either PeerError ())
distributeEnvelopes session = case (openedRepository session, membershipOrganization membership) of
    (Just (Id repository), Just org) -> do
        results <- traverse distribute targets
        pure (sequenceA_ results)
        where
            targets =
                [ member
                | member <- findAllMembers membership
                , isNothing (memberRevokedAt member)
                , memberPeer member /= Id (openedPeer session)
                ]
            distribute member = do
                wrapped <-
                    wrapKeysForMember
                        (openedKeys session)
                        repository
                        (openedPeer session)
                        org
                        (membershipEpoch membership)
                        (memberPeer member)
                        (memberExchangeKey member)
                        (membershipDataKeyVersion membership)
                case wrapped of
                    Left _ -> pure (Left PeerKeyUnavailable)
                    Right envelopes -> Right () <$ writeKeyEnvelopes (openedRoot session) envelopes
    _ -> pure (Left PeerNoOrganization)
    where
        membership = membershipOf session


{- | Organization Root 鍵で新しい Owner として復旧する（9.8.5）。
既存の構成員はすべて失効し、鍵も更新する。
-}
recoverOwnership
    :: KeyStore -> UUID -> FilePath -> RecoveryCode -> IO (Either PeerError Epoch)
recoverOwnership keys peer root code = do
    recovered <- recoverBookKeys keys root peer code
    case recovered of
        Left e -> pure (Left (PeerStore e))
        Right () -> do
            opened <- openBook keys peer (declaredUser "owner") root
            case opened of
                Left e -> pure (Left (PeerStore e))
                Right session -> case openedRepository session of
                    Nothing -> pure (Left PeerNoBook)
                    Just (Id repository) -> do
                        rootSeed <- readKey keys repository peer RootKey
                        public <- ownPublicKeys keys repository peer
                        case (rootSeed, public, membershipOrganization (membershipOf session)) of
                            (Right (Just seed), Just (signing, exchange), Just org) ->
                                case Ed.secretKey (BA.convert seed :: ByteString) of
                                    CryptoFailed _ -> pure (Left PeerKeyUnavailable)
                                    CryptoPassed secret -> do
                                        let
                                            signature =
                                                BA.convert
                                                    ( Ed.sign
                                                        secret
                                                        (Ed.toPublic secret)
                                                        ( ownerRecoveryMessage
                                                            org
                                                            (membershipEpoch (membershipOf session))
                                                            (Id peer)
                                                            signing
                                                            exchange
                                                        )
                                                    )
                                        recorded <-
                                            useCase
                                                session
                                                ( \env state ->
                                                    recoverOwner
                                                        env
                                                        state
                                                        (RecoverOwnerRequest (Id peer) signing exchange signature)
                                                )
                                        case recorded of
                                            Left e -> pure (Left e)
                                            Right (session', _) -> do
                                                rotated <- rotateWithDistribution session' code
                                                pure
                                                    ( membershipEpoch (membershipOf session')
                                                        <$ rotated
                                                    )
                            _ -> pure (Left PeerNoOrganization)
