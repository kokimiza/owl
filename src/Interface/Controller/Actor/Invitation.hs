-- | コントローラー：利用者の招待・参加・取り消し（@owl actor invite@・@join@・@invitations@・@withdraw@、設計書 6.25.8）。
module Interface.Controller.Actor.Invitation
    ( inviteNew
    , inviteExisting
    , join
    , listInvitations
    , withdraw
    )
where

import Data.Functor ((<&>))
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Time.Clock (UTCTime, addUTCTime, getCurrentTime)

import Application.Command.Actor.Manage (inviteActor, inviteNewActor, joinActor, withdrawInvitation)
import Domain.Actor
    ( ActorId
    , ActorRole
    , InvitationId
    , InvitationKey
    , findInvitation
    , invitationFor
    , invitationKeyOf
    , maxInvitationLength
    )
import Domain.Actor.Approval (ActorClaim (..))
import Domain.Book (bookActors, bookIdentity, bookMembership)
import Domain.Book.Settings (bookId)
import Domain.Membership (membershipOrganization)
import Domain.Shared.Actor (Actor (..))
import Domain.Shared.IdResolution (ResolutionResult (..), resolveId)
import Domain.Shared.Reason (mkReason)
import Infrastructure.OpenBook hiding (Malformed)
import Interface.Catalog.Cli.Actor
import Interface.Catalog.Language (Language)
import Interface.Controller.Actor.Administration (actorNameOf, administer)
import Interface.Controller.Actor.Enroll (enrollPasskey)
import Interface.Controller.Actor.Setup (rememberActor)
import Interface.Presenter.Actor.Manage
import Interface.Presenter.Book.Maintenance (Outcome (..))
import Query.ActorView (InvitationView (..), invitationViews)


-- | 新しい利用者を登録して招く。
inviteNew :: Language -> OpenBook -> Text -> ActorRole -> IO Outcome
inviteNew lang session name role =
    invite lang session (\expires key env state -> inviteNewActor env state name role expires key)


-- | 登録してある利用者が、パスキーを足せるように招く。
inviteExisting :: Language -> OpenBook -> ActorId -> IO Outcome
inviteExisting lang session actor =
    invite lang session (\expires key env state -> inviteActor env state actor expires key)


invite :: Language -> OpenBook -> (UTCTime -> InvitationKey -> UseCase InvitationId) -> IO Outcome
invite lang session inviting = do
    now <- getCurrentTime
    secret <- newInvitationSecret
    let
        expires = addUTCTime maxInvitationLength now
    administer lang session (inviting expires (invitationKeyOf secret)) <&> \case
        Left outcome -> outcome
        Right (_, invitation) ->
            case ( membershipOrganization (bookMembership (openedState session))
                 , bookIdentity (openedState session)
                 ) of
                (Just org, Just identity) ->
                    succeeded
                        [ inviteCodeText
                            lang
                            (encodeActorInviteCode (ActorInviteCode org (bookId identity) invitation secret expires))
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
                        <&> invitationFor
            maybe (pure (failed (badInviteCodeText lang) 1)) joinAs target
        where
            joinAs actor = do
                let
                    name = actorNameOf session actor
                enrolled <-
                    enrollPasskey lang (actorCodeOrganization inviteCode) actor name (fromMaybe name label)
                case enrolled of
                    Left failure -> pure (presentPasskeyFailure lang failure)
                    Right (new, prove) ->
                        runInvitationUseCase
                            session {openedActor = User (Registered actor)}
                            (actorCodeSecret inviteCode)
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


listInvitations :: Language -> OpenBook -> IO Outcome
listInvitations lang session =
    getCurrentTime <&> \now ->
        presentInvitations lang (invitationViews now (inactiveInvitations session) (openedState session))


withdraw :: Language -> OpenBook -> Text -> Text -> IO Outcome
withdraw lang session wanted reason = do
    now <- getCurrentTime
    let
        views = invitationViews now (inactiveInvitations session) (openedState session)
    case (resolveId wanted (map invitationViewId views), mkReason reason) of
        (_, Left _) -> pure (failed (badReasonText lang) 2)
        (Resolved invitation, Right reason') ->
            administer lang session (\env state -> withdrawInvitation env state invitation reason')
                <&> either id (const (succeeded [invitationWithdrawnText lang]))
        (Ambiguous _, _) -> pure (failed (invitationAmbiguousText lang wanted) 2)
        _ -> pure (failed (invitationNotFoundText lang wanted) 1)
