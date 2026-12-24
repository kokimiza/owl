{- | 本人確認を伴うユースケースの実行（設計書 6.25.5・6.25.8）。

実行の手順そのもの（下書き→証明・承認→確定）は 'prepareConfirmed' が持つ。
ここには、この端末のサインインの記録と、利用者の招待コードを置く。
-}
module Infrastructure.OpenBook.Actor
    ( runProofUseCase
    , LocalSession (..)
    , loadLocalSession
    , saveLocalSession
    , clearLocalSession
    , currentClaim
    , SignInCeremony
    , beginSession
    , endSession
    , ActorInviteCode (..)
    , encodeActorInviteCode
    , decodeActorInviteCode
    , newInvitationSecret
    , bookPolicy
    , newActorId
    , newSessionId
    )
where

import Control.Applicative ((<|>))
import Control.Exception (IOException, try)
import Control.Monad (guard, when)
import Control.Monad.Except (ExceptT (..), runExceptT, throwError, withExceptT)
import Control.Monad.IO.Class (liftIO)
import Crypto.Random (getRandomBytes)
import Data.Aeson (object, (.:), (.=))
import Data.ByteArray.Encoding (Base (Base16), convertFromBase, convertToBase)
import Data.ByteString (ByteString)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Time.Clock (NominalDiffTime, UTCTime, addUTCTime, getCurrentTime)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime, utcTimeToPOSIXSeconds)
import System.Directory (createDirectoryIfMissing, doesFileExist, removeFile)
import System.FilePath ((</>))

import Data.Aeson qualified as Aeson
import Data.Aeson.Types qualified as AesonTypes
import Data.ByteString qualified as BS
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.UUID.Types qualified as UUID

import Application.Command.Actor.Manage (signInActor, signOutActor)
import Application.Command.Env (CommandEnv (envRecordedAt))
import Domain.Actor
    ( ActorCredential
    , ActorId
    , ApprovalPolicy
    , BookId
    , InvitationId
    , InvitationSecret
    , OrganizationId
    , PasskeyAssertion
    , SessionId
    , SessionTerms (..)
    , findActor
    , findSession
    , invitationSecretBytes
    , isActorActiveAt
    , isSessionEnded
    , maxSessionLength
    , mkInvitationSecret
    , policyAt
    , sessionDigest
    , sessionStart
    , sessionTerms
    )
import Domain.Actor.Approval (ActorClaim (..))
import Domain.Book (bookActors, bookIdentity, bookMembership)
import Domain.Book.Settings (bookId)
import Domain.Membership (membershipEpoch, membershipOrganization)
import Domain.Shared.Actor (Actor (..))
import Domain.Shared.Digest (Digest, HashPurpose (SessionPurpose))
import Domain.Shared.Id (Id (..))
import Infrastructure.Codec (Stored (..), parseStored)
import Infrastructure.IdGen (generateId)
import Infrastructure.OpenBook.Session
import Infrastructure.Passkey (PasskeyFailure)
import Infrastructure.Presence (approvalCandidates)
import Infrastructure.Store.Layout (stateDir, writeDurably)


-- | 所有の証明だけを伴って実行し、保存する（最初のパスキー・招待による参加）。
runProofUseCase
    :: OpenBook -> ProofCeremony -> UseCase r -> IO (Either Failure (OpenBook, r))
runProofUseCase session ceremony useCase =
    prepareConfirmed session Nothing ceremony useCase
        >>= either (pure . Left) (saveCommitted session)


-- セッション（6.25.3） -------------------------------------------------------

{- | この端末のサインインの記録。帳簿のローカル状態に置き、同期しない。

秘密は含まない。セッションの有効性は登録簿（祖先の 'ActorSignedIn'）で確かめるので、
このファイルだけではサインインを主張できない。
-}
data LocalSession = LocalSession {
    localSessionActor :: ActorId
    , localSessionId :: SessionId
    , localSessionExpiresAt :: UTCTime
    }
    deriving stock (Eq, Show)


sessionFile :: FilePath -> FilePath
sessionFile root = stateDir root </> "session.json"


loadLocalSession :: FilePath -> IO (Maybe LocalSession)
loadLocalSession root = do
    bytes <- try (BS.readFile (sessionFile root)) :: IO (Either IOException ByteString)
    pure $ case bytes of
        Left _ -> Nothing
        Right raw -> Aeson.decodeStrict raw >>= parseSession
    where
        parseSession = AesonTypes.parseMaybe $ Aeson.withObject "session" \o -> do
            actor <- o .: "actor" >>= stored
            session <- o .: "session" >>= stored
            expires <- o .: "expiresAt"
            pure (LocalSession actor session expires)
        stored value = either fail pure (parseStored value)


saveLocalSession :: FilePath -> LocalSession -> IO ()
saveLocalSession root session = do
    createDirectoryIfMissing True (stateDir root)
    writeDurably
        root
        False
        (sessionFile root)
        ( Aeson.encode
            ( object
                [ "actor" .= toStored (localSessionActor session)
                , "session" .= toStored (localSessionId session)
                , "expiresAt" .= localSessionExpiresAt session
                ]
            )
        )


clearLocalSession :: FilePath -> IO ()
clearLocalSession root = do
    exists <- doesFileExist (sessionFile root)
    when exists (removeFile (sessionFile root))


{- | 現在の主体の段（10.3）。サインインが有効なら 'SignedIn'、選んだ・既定の利用者が
登録簿にいれば 'Registered'、どちらでもなければ帳簿を開いた主体のまま。
利用者を明示的に選んだときは、別の利用者のサインインを使わない。
-}
currentClaim
    :: OpenBook
    -> Maybe ActorId
    -- ^ 明示的に選んだ利用者（@--actor@）
    -> Maybe ActorId
    -- ^ 既定の利用者（端末の設定）
    -> IO (Actor, Maybe LocalSession)
currentClaim session chosen usual = do
    now <- getCurrentTime
    local <- loadLocalSession (openedRoot session)
    pure case (bookActors state, local) of
        (Just registry, Just found)
            | maybe True (== localSessionActor found) chosen
            , isValid now registry found ->
                (User (SignedIn (localSessionActor found) (localSessionId found)), Just found)
        (Just registry, _)
            | Just actor <- chosen <|> usual
            , maybe False (isActorActiveAt epoch) (findActor actor registry) ->
                (User (Registered actor), Nothing)
        _ -> (openedActor session, Nothing)
    where
        state = openedState session
        epoch = membershipEpoch (bookMembership state)
        isValid now registry found = fromMaybe False do
            actor <- findActor (localSessionActor found) registry
            started <- findSession (localSessionId found) registry
            let
                terms = sessionTerms (sessionStart started)
            pure
                ( localSessionExpiresAt found > now
                    && isActorActiveAt epoch actor
                    && not (isSessionEnded started)
                    && termsPeer terms == Id (openedPeer session)
                    && termsActor terms == localSessionActor found
                    && termsExpiresAt terms > now
                )


-- | サインインの本人確認。組織・SessionDigest・その利用者のパスキーを受け取り、検証した証拠を返す。
type SignInCeremony =
    OrganizationId
    -> Digest 'SessionPurpose
    -> [(ActorId, ActorCredential)]
    -> IO (Either PasskeyFailure (ActorId, PasskeyAssertion 'SessionPurpose))


{- | 利用者としてサインインし、セッションを記録する（6.25.3）。以後の主体は 'SignedIn' になる。
できなければ何も記録せず、主体も変えない。
-}
beginSession
    :: SignInCeremony
    -> NominalDiffTime
    -- ^ セッションの長さ（上限は 'maxSessionLength'）
    -> OpenBook
    -> ActorId
    -> IO (Either Failure (OpenBook, LocalSession))
beginSession ceremony wanted session actor = runExceptT do
    (org, book, registry) <-
        maybe (throwError (Unapproved NoApprover)) pure $
            (,,) <$> membershipOrganization (bookMembership state) <*> bookIdentity state <*> bookActors state
    now <- liftIO getCurrentTime
    sessionId <- liftIO newSessionId
    let
        epoch = membershipEpoch (bookMembership state)
        expires = addUTCTime (min maxSessionLength wanted) now
        terms = SessionTerms sessionId actor (bookId book) (Id (openedPeer session)) now expires epoch
        candidates = filter ((== actor) . fst) (approvalCandidates registry epoch)
        local = LocalSession actor sessionId expires
    when (null candidates) (throwError (Unapproved NoApprover))
    (_, assertion) <-
        withExceptT (Unapproved . PresenceFailed) . ExceptT $
            ceremony org (sessionDigest org terms) candidates
    (saved, ()) <-
        ExceptT $
            runUseCase
                session {openedActor = User (Registered actor), openedPresence = Nothing}
                -- 記録日時は、本人確認の対象にした開始の時刻にする（確認を待つ間に時計が進む。6.25.3）
                (\env current -> signInActor env {envRecordedAt = now} current terms assertion)
    liftIO (saveLocalSession (openedRoot session) local)
    pure
        ( saved {openedActor = User (SignedIn actor sessionId), openedPresence = openedPresence session}
        , local
        )
    where
        state = openedState session


{- | サインアウトを記録する。有効なセッションがなければ 'Nothing'
（期限が過ぎた記録がこの端末に残っていれば片付ける）。以後の主体は 'Registered' に戻る。
-}
endSession :: OpenBook -> IO (Either Failure (Maybe OpenBook))
endSession session =
    currentClaim session Nothing Nothing >>= \case
        (claim@(User (SignedIn actor sessionId)), _) ->
            runUseCase
                session {openedActor = claim, openedPresence = Nothing}
                (\env state -> signOutActor env state sessionId)
                >>= \case
                    Left failure -> pure (Left failure)
                    Right (saved, ()) -> do
                        clearLocalSession (openedRoot session)
                        pure
                            ( Right
                                ( Just
                                    saved {
                                        openedActor = User (Registered actor)
                                        , openedPresence = openedPresence session
                                        }
                                )
                            )
        _ -> Right Nothing <$ clearLocalSession (openedRoot session)


-- 招待コード（6.25.6） -------------------------------------------------------

{- | 利用者の招待コード。組織・帳簿・招待・秘密・期限。

秘密を含むので表示は招待した側の一度だけ。'Show' では中身を示さない。
-}
data ActorInviteCode = ActorInviteCode {
    actorCodeOrganization :: OrganizationId
    , actorCodeBook :: BookId
    , actorCodeInvitation :: InvitationId
    , actorCodeSecret :: InvitationSecret
    , actorCodeExpiresAt :: UTCTime
    }
    deriving stock Eq


instance Show ActorInviteCode where
    show _ = "<利用者の招待コード>"


encodeActorInviteCode :: ActorInviteCode -> Text
encodeActorInviteCode code =
    T.intercalate
        "."
        [ "owl-actor-invite/1"
        , UUID.toText (unId (actorCodeOrganization code))
        , UUID.toText (unId (actorCodeBook code))
        , UUID.toText (unId (actorCodeInvitation code))
        , TE.decodeUtf8 (convertToBase Base16 (invitationSecretBytes (actorCodeSecret code)))
        , T.show (floor (utcTimeToPOSIXSeconds (actorCodeExpiresAt code)) :: Integer)
        ]
    where
        unId (Id u) = u


decodeActorInviteCode :: Text -> Maybe ActorInviteCode
decodeActorInviteCode text = case T.splitOn "." text of
    ["owl-actor-invite/1", org, book, invitation, secret, expiry] -> do
        org' <- Id <$> UUID.fromText org
        book' <- Id <$> UUID.fromText book
        invitation' <- Id <$> UUID.fromText invitation
        secret' <-
            either
                (const Nothing)
                (\raw -> mkInvitationSecret raw)
                (convertFromBase Base16 (TE.encodeUtf8 secret))
        expiry' <- readInteger expiry
        guard (expiry' > 0)
        pure
            ( ActorInviteCode
                org'
                book'
                invitation'
                secret'
                (posixSecondsToUTCTime (fromIntegral (expiry' :: Integer)))
            )
    _ -> Nothing
    where
        readInteger t = case reads (T.unpack t) of
            [(n, "")] -> Just n
            _ -> Nothing


-- | 招待の秘密を新しく作る（32 バイト）。記録するのはハッシュだけ。
newInvitationSecret :: IO InvitationSecret
newInvitationSecret = do
    bytes <- getRandomBytes 32
    case mkInvitationSecret bytes of
        Just secret -> pure secret
        Nothing -> newInvitationSecret


-- | 現在の方針。組織がなければ 'Nothing'。
bookPolicy :: OpenBook -> Maybe ApprovalPolicy
bookPolicy session =
    policyAt
        (membershipEpoch (bookMembership (openedState session)))
        <$> bookActors (openedState session)


-- | 新しい利用者の識別子。
newActorId :: IO ActorId
newActorId = generateId


-- | 新しいセッションの識別子。
newSessionId :: IO SessionId
newSessionId = generateId
