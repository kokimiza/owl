{- | コントローラー：端末の登録・失効・ペアリング（@owl peer@）。
判断は基盤層とドメインにあり、ここは入力の受け取りと表示だけを行う。
-}
module Interface.Controller.Peer.Membership
    ( runPeers
    )
where

import Control.Exception (bracket)
import Data.Maybe (fromMaybe)
import Data.Time.Clock (getCurrentTime)
import Data.UUID.Types (UUID)
import System.IO (hFlush, hGetEcho, hIsEOF, hIsTerminalDevice, hSetEcho, stderr, stdin, stdout)

import Data.ByteString.Char8 qualified as BS
import Data.Text.IO qualified as TIO

import Domain.Membership (memberPeer)
import Domain.Shared.Id (Id (..), parseId)
import Domain.Shared.IdResolution (ResolutionResult (..), resolveId)
import Domain.Shared.Reason (mkReason)
import Infrastructure.OpenBook hiding (Malformed)
import Interface.Catalog.Cli.Maintenance (recoveryCodeUnreadableText)
import Interface.Catalog.Cli.Peer
import Interface.Catalog.Language (Language)
import Interface.Catalog.Token (defaultPeerListen, isApproval)
import Interface.Cli (PeerAction (..), SecretText (..), Subject)
import Interface.Controller.Book.Recovery (confirmRecoveryCode)
import Interface.Controller.Subject (openBookAs)
import Interface.Presenter.Book.Maintenance (Outcome (..))
import Interface.Presenter.Notice (Notice (..), Tone (..))
import Interface.Presenter.Peer.Membership
import Query.ActorView (invitationViews)


-- | hushway の実行ファイル、鍵の置き場、この端末、帳簿のフォルダ。
runPeers
    :: Language -> Subject -> FilePath -> KeyStore -> UUID -> FilePath -> PeerAction -> IO Outcome
runPeers lang subject exe keys peer book = \case
    InvitePeerAction listen address role -> do
        let
            listenText = fromMaybe defaultPeerListen listen
            addressText = fromMaybe listenText address
        case parsePeerAddress listenText of
            Nothing -> pure (Outcome (Notice Failed [badAddressText lang listenText]) 2)
            Just listenAddress -> withSession \session ->
                do
                    entered <- case openedLineage session of
                        Nothing -> pure (Right Nothing)
                        Just _ -> fmap Just <$> readRecovery lang
                    case entered of
                        Left outcome -> pure outcome
                        Right recovery ->
                            inviteAndWait
                                exe
                                session
                                listenAddress
                                addressText
                                role
                                recovery
                                ( \code -> do
                                    TIO.hPutStrLn stdout (inviteCodeText lang code)
                                    maybe (pure ()) (TIO.hPutStrLn stdout) (renderQrCode code)
                                    TIO.hPutStrLn stdout (inviteWaitingText lang)
                                    hFlush stdout
                                )
                                ( \fingerprint -> do
                                    TIO.hPutStr stderr (inviteApproveText lang fingerprint)
                                    hFlush stderr
                                    -- 入力が終わっていれば（端末が閉じた・パイプの終わり）承認しない
                                    ended <- hIsEOF stdin
                                    if ended
                                        then pure False
                                        else isApproval <$> TIO.getLine
                                )
                                >>= either
                                    (pure . presentPeerError lang)
                                    ( \(_, joined, replacement) -> do
                                        confirmed <- maybe (pure True) (confirmRecoveryCode lang) replacement
                                        pure
                                            if confirmed
                                                then presentInviteJoined lang joined
                                                else presentPeerError lang (PeerFailure (NotSaved (StoreFailed RecoveryCodeNotConfirmed)))
                                    )
    JoinPeerAction (SecretText code) -> case decodeInviteCode code of
        Nothing -> pure (Outcome (Notice Failed [badInviteCodeText lang]) 2)
        Just invite ->
            joinWithInvite
                exe
                keys
                peer
                book
                invite
                ( \fingerprint -> do
                    TIO.hPutStrLn stdout (joinFingerprintText lang fingerprint)
                    hFlush stdout
                )
                >>= either (pure . presentPeerError lang) (pure . presentJoined lang)
    ListPeersAction -> withMembers \org epoch members ->
        pure (presentMembers lang peer org epoch members)
    ShowPeerAction wanted -> withMembers \org epoch members -> case wanted of
        Nothing ->
            pure (presentMembers lang peer org epoch (filter (isOwn peer) members))
        Just text -> case resolvePeer text members of
            Left outcome -> pure outcome
            Right target ->
                pure
                    ( presentMembers
                        lang
                        peer
                        org
                        epoch
                        (filter ((== target) . memberPeer) members)
                    )
    ChangePeerRoleAction text role -> withSession \session ->
        case resolvePeer text (membersOf session) of
            Left outcome -> pure outcome
            Right target ->
                changePeerRole session target role
                    >>= either
                        (pure . presentPeerError lang)
                        (pure . presentRoleChanged lang target . snd)
    RevokePeerAction text reason trusted -> withSession \session ->
        case resolvePeer text (membersOf session) of
            Left outcome -> pure outcome
            Right target -> case mkReason reason of
                Left _ -> pure (Outcome (Notice Failed [badReasonText lang]) 2)
                Right reason' ->
                    -- 信頼できる時点が当たらなければ、失効する前に断る（FR-EYR-133）
                    revocationReview keys book peer (unId target) trusted >>= \case
                        Left given ->
                            pure (Outcome (Notice Failed [reviewTrustedUnknownText lang given]) 2)
                        Right checked -> do
                            code <- readRecovery lang
                            case code of
                                Left outcome -> pure outcome
                                Right recovery ->
                                    revokeWithRotation session target reason' (reviewTrusted checked) recovery >>= \case
                                        Left err -> pure (presentPeerError lang err)
                                        Right (saved, epoch) -> do
                                            now <- getCurrentTime
                                            let
                                                views = invitationViews now (inactiveInvitations saved) (openedState saved)
                                            revocationReview keys book peer (unId target) trusted
                                                >>= pure
                                                    . either
                                                        ( \given ->
                                                            Outcome
                                                                ( Notice
                                                                    Failed
                                                                    [ reviewTrustedUnknownText
                                                                        lang
                                                                        given
                                                                    ]
                                                                )
                                                                2
                                                        )
                                                        (presentRevoked lang target epoch views)
        where
            unId (Id u) = u
    where
        withSession act =
            openBookAs lang subject keys peer book
                >>= either pure \session ->
                    ensureOrganization session
                        >>= either (pure . presentPeerError lang) act
        withMembers act = withSession \session ->
            let
                (org, epoch, members) = peerMembers session
            in
                act org epoch members
        membersOf session = let (_, _, members) = peerMembers session in members
        resolvePeer text members = case parseId text of
            Just target
                | target `elem` map memberPeer members -> Right target
            _ -> case resolveId text (map memberPeer members) of
                Resolved target -> Right target
                Ambiguous _ -> Left (Outcome (Notice Failed [peerAmbiguousText lang text]) 2)
                NotFound -> Left (Outcome (Notice Failed [peerNotFoundText lang text]) 1)
                TooShort -> Left (Outcome (Notice Failed [peerNotFoundText lang text]) 1)
                WrongKind _ -> Left (Outcome (Notice Failed [peerNotFoundText lang text]) 1)
                Malformed -> Left (Outcome (Notice Failed [peerNotFoundText lang text]) 1)
        isOwn own member = memberPeer member == Id own


readRecovery :: Language -> IO (Either Outcome RecoveryCode)
readRecovery lang = do
    terminal <- hIsTerminalDevice stdin
    if not terminal
        then pure (Left (Outcome (Notice Failed [terminalRequiredText lang]) 1))
        else do
            TIO.hPutStrLn stderr (recoveryPromptText lang)
            input <- bracket (hGetEcho stdin) (hSetEcho stdin) \_ -> do
                hSetEcho stdin False
                BS.hGetLine stdin
            pure case readRecoveryCode input of
                Left _ -> Left (Outcome (Notice Failed [recoveryCodeUnreadableText lang]) 1)
                Right code -> Right code
