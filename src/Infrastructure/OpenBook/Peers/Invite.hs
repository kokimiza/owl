-- | 招待の発行と、参加してきた端末の確認（9.10.3）。
module Infrastructure.OpenBook.Peers.Invite
    ( inviteAndWait
    , issueInvite
    , waitForJoin
    , verifyJoiner
    , PendingJoin (..)
    , commitJoin
    , admitJoiner
    )
where

import Control.Concurrent.MVar (MVar, newEmptyMVar, takeMVar, tryPutMVar)
import Control.Monad (unless, void, when)
import Control.Monad.Except (ExceptT (..), runExceptT, throwError, withExceptT)
import Control.Monad.IO.Class (liftIO)
import Crypto.Random (getRandomBytes)
import Data.ByteString (ByteString)
import Data.Foldable (traverse_)
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.Text (Text)
import Data.Time.Clock (UTCTime, addUTCTime, diffUTCTime, getCurrentTime)
import Data.UUID.Types (UUID)
import System.Timeout (timeout)

import Data.ByteArray qualified as BA

import Application.Command.Env (Committed (..))
import Application.Command.Membership.AddPeer (addPeer)
import Application.Command.Membership.InvitePeer (invitePeer)
import Application.Command.Membership.RecordInvitationFailure (recordInvitationFailure)
import Application.Port.Membership.AddPeer (AddPeerRequest (..))
import Application.Port.Membership.InvitePeer
    ( InvitePeerRequest (..)
    , InvitePeerResponse (..)
    )
import Application.Port.Membership.RecordInvitationFailure (RecordInvitationFailureRequest (..))
import Domain.Book (bookMembership)
import Domain.Membership
import Domain.Shared.Id (Id (..))
import Infrastructure.Engine
    ( Authenticator (..)
    , EngineConfig (..)
    , EngineEvents (..)
    , noSync
    , withEngine
    )
import Infrastructure.Ipc.Message (Address, Discovery (..), exporterBytes)
import Infrastructure.Membership
import Infrastructure.OpenBook.Peers.Common
import Infrastructure.OpenBook.Peers.Response
import Infrastructure.OpenBook.Session
import Infrastructure.PairingLog (logPairingFailure)
import Infrastructure.Passkey (PasskeyFailure (PasskeyCredentialInvalid))
import Query.NetworkPulse (Telemetry (..))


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
    -> Maybe RecoveryCode
    -> (Text -> IO ())
    -- ^ 招待コードの表示
    -> (Text -> IO Bool)
    -- ^ 指紋の承認
    -> IO (Either PeerError (OpenBook, PeerId, Maybe RecoveryCode))
inviteAndWait exe session0 listen address role recovery showCode approve = do
    issued <- issueInvite session0 address role
    case issued of
        Left e -> pure (Left e)
        Right (session, terms, code) -> do
            showCode (encodeInviteCode code)
            next <- newIORef Nothing
            result <-
                waitForJoin exe session terms (codeExpiresAt code) listen approve (fmap (\c -> (c, next)) recovery)
            rotated <- readIORef next
            pure (fmap (\(saved, peer) -> (saved, peer, rotated)) result)


type Rotation = Maybe (RecoveryCode, IORef (Maybe RecoveryCode))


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
        expires = addUTCTime invitationLifetime now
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
    -> Rotation
    -> IO (Either PeerError (OpenBook, PeerId))
waitForJoin exe session terms expires listen approve rotation = do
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
                    verifyJoiner
                        rotation
                        sessionRef
                        pendingRef
                        done
                        terms
                        approve
                        (exporterBytes exporter)
                        claimed
                        proof
                , authPair = \_ -> fmap pendingResponse <$> readIORef pendingRef
                , -- 参加した端末が検証を終えて参加を確定したと知らせてから、こちらも書き込む（9.10.3）
                  authPaired = \_ payload -> do
                    when (payload == pairAck) do
                        pending <- readIORef pendingRef
                        committed <- maybe (pure (Left PeerPairingFailed)) commitJoin pending
                        void (tryPutMVar done committed)
                    pure Nothing
                }
        config = EngineConfig exe peer listen [] authenticator NoDiscovery noSync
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


-- | 参加の要求を確かめる。通らなければ理由をログに残し、試行の失敗として数える理由なら帳簿に記録する。
verifyJoiner
    :: Rotation
    -> IORef OpenBook
    -> IORef (Maybe PendingJoin)
    -> MVar (Either PeerError OpenBook)
    -> PairTerms
    -> (Text -> IO Bool)
    -> ByteString
    -> UUID
    -> ByteString
    -> IO Bool
verifyJoiner rotation sessionRef pendingRef done terms approve exporter claimed proof = do
    session <- readIORef sessionRef
    admitted <- admitWith rotation session terms approve exporter claimed proof
    case admitted of
        Right pending -> do
            writeIORef pendingRef (Just pending)
            pure True
        Left (reason, ended) -> do
            -- 理由はログにだけ残す（9.10.3）。相手と帳簿には区別を渡さない
            logPairingFailure (openedRoot session) (termsInvite terms) reason
            when (isCountedFailure reason) do
                recorded <-
                    useCase
                        session
                        ( \env state ->
                            recordInvitationFailure env state (RecordInvitationFailureRequest (termsInvite terms))
                        )
                either (const (pure ())) (writeIORef sessionRef . fst) recorded
            traverse_ (void . tryPutMVar done . Left) ended
            pure False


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
admitJoiner = admitWith Nothing


admitWith
    :: Rotation
    -> OpenBook
    -> PairTerms
    -> (Text -> IO Bool)
    -> ByteString
    -- ^ Exporter
    -> UUID
    -- ^ 接続で名乗った端末
    -> ByteString
    -> IO (Either (PairingFailure, Maybe PeerError) PendingJoin)
admitWith rotation session terms approve exporter claimed proof = runExceptT do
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
    let
        register env state = addPeer env state (AddPeerRequest invite secret (Id claimed) signing exchange (termsRole terms))
        noPasskey _ _ = pure (Left PasskeyCredentialInvalid)
    (committed, rotated) <- withExceptT
        (\failure -> (RegistrationRefused, Just (PeerFailure failure)))
        $ case rotation of
            Nothing -> do
                prepared <- ExceptT (prepareUseCase session register)
                pure (prepared, pure ())
            Just (code, next) -> do
                (prepared, replacement) <- ExceptT (prepareRecovery session code noPasskey register)
                pure (prepared, writeIORef next (Just replacement))
    (pins, envelopes, response) <-
        withExceptT
            (\e -> (ResponseUnprepared, Just e))
            ( ExceptT
                ( preparePairResponse
                    session
                    (bookMembership (committedState (preparedTx committed)))
                    terms
                    (Id claimed)
                    exchange
                )
            )
    pure
        PendingJoin {
            pendingResponse = response
            , pendingCommit = runExceptT do
                ExceptT (either (const (Left PeerKeyUnavailable)) Right <$> pins)
                (saved, _) <- ExceptT (either (Left . PeerFailure) Right <$> saveCommitted session committed)
                liftIO rotated
                liftIO (writeKeyEnvelopes (openedRoot session) envelopes)
                pure saved
            }
    where
        refuse reason = throwError (reason, Nothing)
