-- | 招待コードによる参加と、招待した端末の確認。
module Infrastructure.OpenBook.Peers.Join
    ( joinWithInvite
    , dialJoin
    , verifyInviter
    , acceptPairResponse
    )
where

import Control.Concurrent (threadDelay)
import Control.Concurrent.MVar (newEmptyMVar, takeMVar, tryPutMVar)
import Control.Monad (unless, void)
import Control.Monad.Except (ExceptT (..), runExceptT, throwError)
import Control.Monad.IO.Class (liftIO)
import Data.ByteString (ByteString)
import Data.Maybe (isJust)
import Data.Text (Text)
import Data.Time.Clock (diffUTCTime, getCurrentTime)
import Data.UUID.Types (UUID)
import System.Directory (doesDirectoryExist)
import System.Timeout (timeout)

import Domain.Book (BookId, bookMembership)
import Domain.Membership
import Domain.Shared.Epoch (Epoch (..))
import Domain.Shared.Id (Id (..))
import Infrastructure.Crypto.KeyStore (stagedKeyStore)
import Infrastructure.Engine
    ( Authenticator (..)
    , EngineConfig (..)
    , EngineEvents (..)
    , noSync
    , withEngine
    )
import Infrastructure.Ipc.Message
    ( Address
    , Discovery (..)
    , exporterBytes
    , parseAddress
    , unspecifiedFor
    )
import Infrastructure.Lineage.Chronicle (Chronicle (..))
import Infrastructure.Lineage.Envelope (recordEnvelope)
import Infrastructure.Lineage.KeyRing (takeDelivered)
import Infrastructure.Membership
import Infrastructure.OpenBook.Peers.Common
import Infrastructure.OpenBook.Peers.Response
import Infrastructure.OpenBook.Session
import Infrastructure.OpenBook.Session.Lineage (deskFor, lineageIn, recordFolder)
import Infrastructure.Store.Identity (loadIdentity)
import Infrastructure.Store.Tx (StoredBook (..), loadBook)
import Query.NetworkPulse (ConnRole (..), Telemetry (..))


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
        config = EngineConfig exe peer listen [address] authenticator NoDiscovery noSync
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
    recorded <- doesDirectoryExist (recordFolder root)
    if recorded
        then do
            opened <- lineageIn keys peer root False
            pure case opened of
                Right (Just (_, chronicle, _))
                    | membershipOrganization membership == Just (codeOrganization code)
                    , isJust (currentMember (Id claimed) membership) ->
                        verifyPeerProof
                            membership
                            (codeOrganization code)
                            (codeBook code)
                            peer
                            connRole
                            claimed
                            (exporterBytes exporter)
                            proof
                    where
                        membership = bookMembership (chronicled chronicle)
                _ -> True
        else verifyStored
    where
        verifyStored = do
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
        (joined, envelopes, recordPayloads) <- maybe refused pure (decodePairResponse payload)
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
        inviter <-
            maybe
                refused
                pure
                (findVouchingInviter (Id claimed) (joinedInviterEpoch joined) (Id peer) provisional)
        unless (verifyJoinedMembership (memberSigningKeyBytes (memberSigningKey inviter)) joined) refused
        ExceptT
            (either (const (Left PeerPairingFailed)) Right <$> writeTrustedPins staged repository peer members)
        ExceptT
            ( either (const (Left PeerPairingFailed)) Right
                <$> acceptKeyEnvelopes staged repository peer provisional envelopes
            )
        -- 記録の鍵の封筒を取り込む。名前と中身の合わない鍵は取り込まれない
        ExceptT
            ( either (const (Left PeerPairingFailed)) (const (Right ()))
                <$> takeDelivered (deskFor staged peer book) (map recordEnvelope recordPayloads)
            )
        -- 手元の複製は組織の作成・PeerAdded より前のことがある。受け取った鍵で読めることと、組織が食い違わないことを確かめる
        recorded <- liftIO (doesDirectoryExist (recordFolder root))
        if recorded
            then do
                opened <- liftIO (lineageIn staged peer root False)
                case opened of
                    Right (Just (_, chronicle, _)) ->
                        unless
                            (all (== org) (membershipOrganization (bookMembership (chronicled chronicle))))
                            refused
                    _ -> refused
            else do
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
