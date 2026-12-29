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

import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Time.Format.ISO8601 (iso8601Show)
import Data.UUID.Types (UUID)

import Data.Text qualified as T

import Application.Command.Actor.Manage
    ( changeActorRole
    , changeApprovalPolicy
    , retireActor
    , revokeCredential
    )
import Domain.Actor
    ( ActorId
    , ApprovalPolicy (..)
    )
import Domain.Actor.Approval (ActorClaim (..))
import Domain.Book (bookMembership)
import Domain.Membership (membershipEpoch)
import Domain.Shared.Actor (Actor (..))
import Domain.Shared.Id (displayId, parseId)
import Domain.Shared.Reason (mkReason)
import Infrastructure.OpenBook hiding (ApprovalRequired, Malformed)
import Interface.Catalog.Cli.Actor
import Interface.Catalog.Language (Language)
import Interface.Catalog.Token (defaultActorName)
import Interface.Cli (ActorAction (..), SecretText (..), Subject, usualSubject)
import Interface.Controller.Actor.Administration (actorNameOf, administer)
import Interface.Controller.Actor.Invitation
import Interface.Controller.Actor.Setup (Setup (..), setupActor, signIn)
import Interface.Controller.Subject (openAs, openBookAs, resolveActor)
import Interface.Preferences (loadDefaultActor)
import Interface.Presenter.Actor.Manage
import Interface.Presenter.Book.Maintenance (Outcome (..))
import Query.ActorView (ActorView (..), actorViews, currentPolicy, findActiveCredential)


-- | 鍵の置き場、この端末、帳簿のフォルダ。
runActors :: Language -> Subject -> KeyStore -> UUID -> FilePath -> ActorAction -> IO Outcome
runActors lang subject keys peer book action = withSession \session ->
    case action of
        SetupActorAction name withPasskey label requireApproval ->
            setupActor lang session (Setup name withPasskey label requireApproval False Nothing)
        InviteActorAction name role ->
            inviteNew lang session name role
        InvitePasskeyAction target -> case resolveActor lang session target of
            Left outcome -> pure outcome
            Right actor -> inviteExisting lang session actor
        JoinActorAction (SecretText code) label -> join lang session code label
        ListInvitationsAction -> listInvitations lang session
        WithdrawInvitationAction wanted reason -> withdraw lang session wanted reason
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
                        >>= \case
                            Left outcome -> pure outcome
                            Right (after, ()) -> do
                                -- 引退させても端末の登録は残る。使っていた端末を警告する
                                used <- devicesUsedBy keys book peer actor
                                pure
                                    ( succeeded
                                        ( retiredText lang (actorNameOf after actor)
                                            : [retiredDevicesText lang | not (null used)]
                                                <> [ retiredDeviceText lang (displayId device)
                                                   | device <- used
                                                   ]
                                        )
                                    )
        RevokePasskeyAction text label reason -> case resolveActor lang session text of
            Left outcome -> pure outcome
            Right actor -> case mkReason reason of
                Left _ -> pure (failed (badReasonText lang) 2)
                Right reason' -> case findActiveCredential (openedState session) actor label of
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
            openBookAs lang subject keys peer book
                >>= either pure \session ->
                    ensureOrganization session
                        >>= either
                            (pure . const (failed (noOrganizationText lang) 1))
                            act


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
