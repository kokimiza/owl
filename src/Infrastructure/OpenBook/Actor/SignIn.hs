-- | サインインとサインアウト（設計書 6.25.3）。
module Infrastructure.OpenBook.Actor.SignIn
    ( SignInCeremony
    , beginSession
    , endSession
    )
where

import Control.Monad (when)
import Control.Monad.Except (ExceptT (..), runExceptT, throwError, withExceptT)
import Control.Monad.IO.Class (liftIO)
import Data.Time.Clock (NominalDiffTime, getCurrentTime)

import Application.Command.Actor.Manage (signInActor, signInActorByApproval, signOutActor)
import Application.Command.Env (CommandEnv (envRecordedAt))
import Domain.Actor
    ( ActorCredential
    , ActorId
    , LocalSession (..)
    , OrganizationId
    , PasskeyAssertion
    , SessionTerms (..)
    , approvalCandidates
    , assertedEvidence
    , credentialId
    , sessionDigest
    , sessionEnd
    )
import Domain.Actor.Approval (ActorClaim (..))
import Domain.Book (bookActors, bookIdentity, bookMembership)
import Domain.Book.Settings (bookId)
import Domain.Membership (membershipEpoch, membershipOrganization)
import Domain.Shared.Actor (Actor (..), signedOut)
import Domain.Shared.Digest (Digest, HashPurpose (SessionPurpose), digestHex, parseSha256)
import Domain.Shared.Id (Id (..))
import Infrastructure.OpenBook.Actor.Session
import Infrastructure.OpenBook.Session
import Infrastructure.OpenBook.Session.Sandbox (asCanonical, backInto)
import Infrastructure.Passkey (PasskeyFailure (..))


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
beginSession ceremony wanted opened actor = runExceptT do
    session <- withExceptT NotSaved (ExceptT (asCanonical opened))
    let
        state = openedState session
    (org, book, registry) <-
        maybe (throwError (Unapproved NoApprover)) pure $
            (,,) <$> membershipOrganization (bookMembership state) <*> bookIdentity state <*> bookActors state
    now <- liftIO getCurrentTime
    sessionId <- liftIO newSessionId
    let
        epoch = membershipEpoch (bookMembership state)
        expires = sessionEnd wanted now
        terms = SessionTerms sessionId actor (bookId book) (Id (openedPeer session)) now expires epoch
        candidates = filter ((== actor) . fst) (approvalCandidates registry epoch)
        local = LocalSession actor sessionId expires
    when (null candidates) (throwError (Unapproved NoApprover))
    (saved, ()) <- case openedLineage session of
        -- 記録のある帳簿では、本人確認はセッション開始の記録への連名である。一度の確認で済む
        Just _ -> case candidates of
            (_, credential) : _ -> ExceptT do
                let
                    presence =
                        Presence (Just actor) True \request ->
                            case parseSha256 (digestHex (requestDigest request)) of
                                Nothing -> pure (Left PasskeyCredentialInvalid)
                                Just challenge ->
                                    fmap (assertedEvidence . snd)
                                        <$> ceremony
                                            (requestOrganization request)
                                            challenge
                                            [(actor, c) | c <- requestCredentials request]
                    opened' = session {openedActor = User (Registered actor), openedPresence = Nothing}
                prepareConfirmed
                    opened'
                    (Just (presence, actor))
                    (\_ _ -> pure (Left PasskeyCredentialInvalid))
                    ( \env current ->
                        signInActorByApproval env {envRecordedAt = now} current terms (credentialId credential)
                    )
                    >>= either (pure . Left) (saveCommitted opened')
            [] -> throwError (Unapproved NoApprover)
        Nothing -> do
            (_, assertion) <-
                withExceptT (Unapproved . PresenceFailed) . ExceptT $
                    ceremony org (sessionDigest org terms) candidates
            ExceptT $
                runUseCase
                    session {openedActor = User (Registered actor), openedPresence = Nothing}
                    -- 記録日時は、本人確認の対象にした開始の時刻にする（確認を待つ間に時計が進む。6.25.3）
                    (\env current -> signInActor env {envRecordedAt = now} current terms assertion)
    liftIO (saveLocalSession (openedRoot session) local)
    continued <-
        withExceptT NotSaved . ExceptT $
            backInto
                opened
                saved {openedActor = User (SignedIn actor sessionId), openedPresence = openedPresence opened}
    pure (continued, local)


{- | サインアウトを記録する。有効なセッションがなければ 'Nothing'
（期限が過ぎた記録がこの端末に残っていれば片付ける）。以後の主体は 'Registered' に戻る。
-}
endSession :: OpenBook -> IO (Either Failure (Maybe OpenBook))
endSession opened = runExceptT do
    session <- withExceptT NotSaved (ExceptT (asCanonical opened))
    liftIO (currentClaim session Nothing Nothing) >>= \case
        (claim@(User (SignedIn _ sessionId)), _) -> do
            (saved, ()) <-
                ExceptT $
                    runUseCase
                        session {openedActor = claim, openedPresence = Nothing}
                        (\env state -> signOutActor env state sessionId)
            liftIO (clearLocalSession (openedRoot session))
            fmap Just . withExceptT NotSaved . ExceptT $
                backInto opened saved {openedActor = signedOut claim, openedPresence = openedPresence opened}
        _ -> Nothing <$ liftIO (clearLocalSession (openedRoot session))
