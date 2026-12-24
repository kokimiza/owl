{- | コントローラー：利用者と本人確認（@owl actor@・@signin@・@signout@・@whoami@）。

判断はドメインと基盤層にあり、ここは入力の受け取りと表示だけを行う。
承認が必要な操作はパスキーの儀式を通し、失敗したら何も変更しない（AU5）。
-}
module Interface.Controller.Actor.Manage
    ( runActors
    , runSignIn
    , runSignOut
    , runWhoAmI
    )
where

import Data.Bifunctor (first)
import Data.Functor ((<&>))
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Time.Clock (addUTCTime, getCurrentTime)
import Data.Time.Format.ISO8601 (iso8601Show)
import Data.UUID.Types (UUID)

import Data.Text qualified as T

import Application.Command.Actor.Manage
    ( changeActorRole
    , changeApprovalPolicy
    , inviteActor
    , joinActor
    , retireActor
    , revokeCredential
    )
import Domain.Actor
    ( ActorId
    , ApprovalPolicy (..)
    , CredentialId
    , InvitationTarget (..)
    , findInvitation
    , hashInvitationSecret
    , invitationTarget
    )
import Domain.Actor.Approval (ActorClaim (..))
import Domain.Book (bookActors, bookIdentity, bookMembership)
import Domain.Book.Settings (bookId)
import Domain.Membership (membershipEpoch, membershipOrganization)
import Domain.Shared.Actor (Actor (..))
import Domain.Shared.Id (displayId, parseId)
import Domain.Shared.Reason (mkReason)
import Infrastructure.OpenBook hiding (ApprovalRequired, Malformed)
import Interface.Catalog.Cli.Actor
import Interface.Catalog.Language (Language)
import Interface.Catalog.Token (defaultActorName)
import Interface.Cli (ActorAction (..), SecretText (..), Subject, usualSubject)
import Interface.Controller.Actor.Enroll (enrollPasskey)
import Interface.Controller.Actor.Setup (Setup (..), rememberActor, setupActor, signIn)
import Interface.Controller.Subject (openAs, resolveActor)
import Interface.Preferences (loadDefaultActor)
import Interface.Presenter.Actor.Manage
import Interface.Presenter.Book.Maintenance (Outcome (..))
import Query.ActorView (ActorView (..), CredentialView (..), actorViews, currentPolicy)


-- | 鍵の置き場、この端末、帳簿のフォルダ。
runActors :: Language -> Subject -> KeyStore -> UUID -> FilePath -> ActorAction -> IO Outcome
runActors lang subject keys peer book action = withSession \session ->
    case action of
        SetupActorAction name withPasskey label requireApproval ->
            setupActor lang session (Setup name withPasskey label requireApproval False)
        InviteActorAction name role ->
            invite lang session (NewActor name role)
        InvitePasskeyAction target -> case resolveActor lang session target of
            Left outcome -> pure outcome
            Right actor -> invite lang session (ExistingActor actor)
        JoinActorAction (SecretText code) label -> join lang session code label
        ListActorsAction -> pure (listOutcome lang session Nothing)
        ShowActorAction wanted -> pure $ case wanted of
            Nothing -> listOutcome lang session Nothing
            Just text -> case resolveActor lang session text of
                Left outcome -> outcome
                Right actor -> listOutcome lang session (Just actor)
        ChangeActorRoleAction text role -> case resolveActor lang session text of
            Left outcome -> pure outcome
            Right actor ->
                administer lang session (\env state -> changeActorRole env state actor role)
                    >>= pure
                        . either
                            id
                            (const (succeeded [roleChangedText lang (actorNameOf session actor) (roleText lang (Just role))]))
        RetireActorAction text reason -> case resolveActor lang session text of
            Left outcome -> pure outcome
            Right actor -> case mkReason reason of
                Left _ -> pure (failed (badReasonText lang) 2)
                Right reason' ->
                    administer lang session (\env state -> retireActor env state actor reason')
                        >>= pure . either id (const (succeeded [retiredText lang (actorNameOf session actor)]))
        RevokePasskeyAction text label reason -> case resolveActor lang session text of
            Left outcome -> pure outcome
            Right actor -> case mkReason reason of
                Left _ -> pure (failed (badReasonText lang) 2)
                Right reason' -> case credentialOf session actor label of
                    Nothing -> pure (failed (credentialNotFoundText lang label) 1)
                    Just credential ->
                        administer
                            lang
                            session
                            (\env state -> revokeCredential env state actor credential reason')
                            >>= pure . either id (const (succeeded [credentialRevokedDoneText lang label]))
        ActorPolicyAction require ->
            administer
                lang
                session
                ( \env state ->
                    changeApprovalPolicy
                        env
                        state
                        (if require then ApprovalRequired else ApprovalOptional)
                )
                >>= pure
                    . either
                        id
                        ( const
                            ( succeeded
                                [ if require
                                    then policyRequiredDoneText lang
                                    else policyOptionalDoneText lang
                                ]
                            )
                        )
    where
        withSession act =
            openAs lang subject keys peer book
                >>= either pure \session ->
                    ensureOrganization session
                        >>= either
                            (pure . const (failed (noOrganizationText lang) 1))
                            act


invite :: Language -> OpenBook -> InvitationTarget -> IO Outcome
invite lang session target = do
    now <- getCurrentTime
    secret <- newInvitationSecret
    let
        expires = addUTCTime (24 * 60 * 60) now
    result <-
        administer
            lang
            session
            ( \env state ->
                inviteActor env state target expires (hashInvitationSecret secret)
            )
    pure $ case result of
        Left outcome -> outcome
        Right (_, invitation) ->
            case ( membershipOrganization (bookMembership (openedState session))
                 , bookIdentity (openedState session)
                 ) of
                (Just org, Just identity) ->
                    succeeded
                        [ inviteCodeText
                            lang
                            ( encodeActorInviteCode
                                ( ActorInviteCode
                                    org
                                    (bookId identity)
                                    invitation
                                    secret
                                    expires
                                )
                            )
                        ]
                _ -> failed (noOrganizationText lang) 1


join :: Language -> OpenBook -> Text -> Maybe Text -> IO Outcome
join lang session code label = case decodeActorInviteCode code of
    Nothing -> pure (failed (badInviteCodeText lang) 2)
    Just inviteCode
        | Just (actorCodeOrganization inviteCode)
            /= membershipOrganization (bookMembership (openedState session))
            || Just (actorCodeBook inviteCode)
                /= (bookId <$> bookIdentity (openedState session)) ->
            pure (failed (inviteBookMismatchText lang) 1)
        | otherwise -> do
            let
                registry = bookActors (openedState session)
                target =
                    registry
                        >>= findInvitation (actorCodeInvitation inviteCode)
                        <&> invitationTarget
            case target of
                Nothing -> pure (failed (badInviteCodeText lang) 1)
                Just (NewActor name _) -> joinAs name Nothing
                Just (ExistingActor actor) ->
                    joinAs (actorNameOf session actor) (Just actor)
        where
            joinAs name existing = do
                actor <- maybe newActorId pure existing
                enrolled <-
                    enrollPasskey lang (actorCodeOrganization inviteCode) actor name (fromMaybe name label)
                case enrolled of
                    Left failure -> pure (presentPasskeyFailure lang failure)
                    Right (new, prove) ->
                        runProofUseCase
                            session {openedActor = User (Registered actor)}
                            prove
                            ( \env state ->
                                joinActor
                                    env
                                    state
                                    (actorCodeInvitation inviteCode)
                                    (actorCodeSecret inviteCode)
                                    actor
                                    new
                            )
                            >>= \case
                                Left failure -> pure (presentActorFailure lang failure)
                                Right _ -> do
                                    remembered <- rememberActor lang name actor
                                    pure (succeeded (joinDoneText lang name : remembered))


-- | 管理の操作を実行する。方針が承認を求めれば 'runUseCase' がパスキーの承認を通し、失敗したら変更しない。
administer :: Language -> OpenBook -> UseCase r -> IO (Either Outcome (OpenBook, r))
administer lang session useCase =
    first (presentActorFailure lang) <$> runUseCase session useCase


runSignIn :: Language -> KeyStore -> UUID -> FilePath -> Maybe Text -> IO Outcome
runSignIn lang keys peer book wanted =
    openAs lang usualSubject keys peer book
        >>= either pure \session ->
            ensureOrganization session
                >>= either (pure . const (failed (noOrganizationText lang) 1)) \session' -> do
                    preferred <- fmap (>>= parseId) loadDefaultActor
                    let
                        resolved = case wanted of
                            Just text -> resolveActor lang session' text
                            Nothing -> case preferred of
                                Just actor -> Right actor
                                Nothing -> Left (failed (noApproverText lang) 1)
                    case resolved of
                        Left outcome -> pure outcome
                        Right actor -> signIn lang session' actor


runSignOut :: Language -> KeyStore -> UUID -> FilePath -> IO Outcome
runSignOut lang keys peer book =
    openAs lang usualSubject keys peer book
        >>= either pure \session ->
            endSession session
                >>= pure . \case
                    Left failure -> presentActorFailure lang failure
                    Right Nothing -> failed (notSignedInText lang) 1
                    Right (Just _) -> succeeded [signOutDoneText lang]


runWhoAmI :: Language -> KeyStore -> UUID -> FilePath -> IO Outcome
runWhoAmI lang keys peer book =
    openAs lang usualSubject keys peer book
        >>= either pure \session -> do
            preferred <- fmap (>>= parseId) loadDefaultActor
            (claim, local) <- currentClaim session Nothing preferred
            let
                policyLine = case currentPolicy (openedState session) of
                    Just policy -> [whoPolicyText lang (policyText lang policy)]
                    Nothing -> []
                who = case claim of
                    User (SignedIn actor _) ->
                        whoSignedInText
                            lang
                            (actorNameOf session actor)
                            (displayId actor)
                            ( maybe
                                T.empty
                                (T.pack . iso8601Show . localSessionExpiresAt)
                                local
                            )
                    User (Registered actor) ->
                        whoRegisteredText
                            lang
                            (actorNameOf session actor)
                            (displayId actor)
                    User (Declared name) -> whoDeclaredText lang name
                    _ -> whoDeclaredText lang defaultActorName
            pure (succeeded (who : policyLine))


listOutcome :: Language -> OpenBook -> Maybe ActorId -> Outcome
listOutcome lang session wanted =
    presentActors
        lang
        (membershipEpoch (bookMembership (openedState session)))
        (fromMaybe ApprovalOptional (currentPolicy (openedState session)))
        ( filter
            (\actor -> maybe True (== actorViewId actor) wanted)
            (actorViews (openedState session))
        )


actorNameOf :: OpenBook -> ActorId -> Text
actorNameOf session actor =
    maybe (displayId actor) actorViewName $
        listToMaybe'
            [ view
            | view <- actorViews (openedState session)
            , actorViewId view == actor
            ]
    where
        listToMaybe' = \case
            x : _ -> Just x
            [] -> Nothing


credentialOf :: OpenBook -> ActorId -> Text -> Maybe CredentialId
credentialOf session actor label =
    case [ credential
         | view <- actorViews (openedState session)
         , actorViewId view == actor
         , credential <- actorViewCredentials view
         , credentialViewLabel credential == label
         , credentialViewActive credential
         ] of
        [credential] -> Just (credentialViewId credential)
        _ -> Nothing
