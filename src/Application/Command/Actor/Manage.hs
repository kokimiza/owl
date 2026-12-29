{- | 利用者と本人確認のユースケース（設計書 6.25、FR-ACT-*）。

判断はすべて 'Domain.Actor.decide' が行う。ここでは実行文脈から
'Domain.Actor.ActorContext' を組み立て、一つの Tx にまとめるだけである。
承認・所有の証明の検証済みの事実は文脈（'envApproval'・'envProofAssertions'）で受け取る。
-}
module Application.Command.Actor.Manage
    ( actorContext
    , registerActor
    , registerFirstOwner
    , inviteNewActor
    , inviteActor
    , withdrawInvitation
    , joinActor
    , addCredential
    , revokeCredential
    , changeActorRole
    , retireActor
    , changeApprovalPolicy
    , signInActor
    , signInActorByApproval
    , signOutActor
    )
where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Data.Time.Clock (UTCTime)

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Domain.Actor
    ( ActorCommand (..)
    , ActorContext (..)
    , ActorError (InvitationInvalid)
    , ActorId
    , ActorRole (..)
    , ApprovalPolicy
    , CredentialId
    , InvitationFlaw (InvitationUnknown)
    , InvitationId
    , InvitationKey
    , InvitationSecret
    , NewCredential
    , PasskeyAssertion
    , SessionId
    , SessionTerms
    , registryOrganization
    , signJoining
    )
import Domain.Book
    ( BookCommand (..)
    , BookError (BookActorError)
    , BookState
    , bookActors
    , bookIdentity
    , bookMembership
    )
import Domain.Book.Settings (bookId)
import Domain.Membership (membershipEpoch)
import Domain.Shared.Digest (HashPurpose (..))
import Domain.Shared.Reason (Reason)


actorContext :: CommandEnv -> BookState -> ActorContext
actorContext env state =
    ActorContext {
        ctxBook = maybe (freshId 9 env) bookId (bookIdentity state)
        , ctxPeer = envPeer env
        , ctxEpoch = membershipEpoch (bookMembership state)
        , ctxRecordedAt = envRecordedAt env
        , ctxApproval = envApproval env
        , ctxRootSigned = False
        , ctxProofDigest = envProofDigest env
        , ctxProofs = envProofAssertions env
        , ctxDraft = envDraft env
        }


runActor
    :: CommandEnv -> BookState -> ActorCommand -> Either AppError (Committed ())
runActor env state command =
    commitCommands env state (WriteActor (actorContext env state) command :| [])


registerActor
    :: CommandEnv -> BookState -> Text -> ActorRole -> Either AppError (Committed ActorId)
registerActor env state name role =
    let
        actor = freshId 1 env
    in
        (actor <$) <$> runActor env state (RegisterActor actor name role)


{- | 最初の利用者を Owner として登録し、パスキーがあれば同じ記録で足す。

登録と最初のパスキーは、復旧コードで一度に認める。分けて記録すると、途中で止まったときに
新しい復旧コードを利用者が知らないままになる。
-}
registerFirstOwner
    :: CommandEnv -> BookState -> ActorId -> Text -> Maybe NewCredential -> Either AppError (Committed ())
registerFirstOwner env state actor name credential =
    commitCommands
        env
        state
        ( WriteActor context (RegisterActor actor name Owner)
            :| [WriteActor context (AddCredential actor new) | Just new <- [credential]]
        )
    where
        context = actorContext env state


-- | 新しい利用者を登録し、同じ記録で、その利用者を招く。
inviteNewActor
    :: CommandEnv
    -> BookState
    -> Text
    -> ActorRole
    -> UTCTime
    -> InvitationKey
    -> Either AppError (Committed InvitationId)
inviteNewActor env state name role expires key =
    (invitation <$)
        <$> commitCommands
            env
            state
            ( WriteActor context (RegisterActor actor name role)
                :| [WriteActor context (InviteActor invitation actor key expires)]
            )
    where
        context = actorContext env state
        invitation = freshId 1 env
        actor = freshId 2 env


-- | 登録してある利用者を、パスキーを足すように招く。
inviteActor
    :: CommandEnv
    -> BookState
    -> ActorId
    -> UTCTime
    -> InvitationKey
    -> Either AppError (Committed InvitationId)
inviteActor env state actor expires key =
    (invitation <$) <$> runActor env state (InviteActor invitation actor key expires)
    where
        invitation = freshId 1 env


withdrawInvitation
    :: CommandEnv -> BookState -> InvitationId -> Reason -> Either AppError (Committed ())
withdrawInvitation env state invitation reason =
    runActor env state (WithdrawInvitation invitation reason)


joinActor
    :: CommandEnv
    -> BookState
    -> InvitationId
    -> InvitationSecret
    -> ActorId
    -> NewCredential
    -> Either AppError (Committed ())
joinActor env state invitation secret actor credential = case bookActors state of
    Nothing -> Left (Rejected [BookActorError (InvitationInvalid InvitationUnknown)])
    Just registry ->
        runActor env state $
            JoinActor
                invitation
                (signJoining secret (registryOrganization registry) invitation actor credential)
                actor
                credential


addCredential
    :: CommandEnv -> BookState -> ActorId -> NewCredential -> Either AppError (Committed ())
addCredential env state actor credential =
    runActor env state (AddCredential actor credential)


revokeCredential
    :: CommandEnv
    -> BookState
    -> ActorId
    -> CredentialId
    -> Reason
    -> Either AppError (Committed ())
revokeCredential env state actor credential reason =
    runActor env state (RevokeCredential actor credential reason)


changeActorRole
    :: CommandEnv -> BookState -> ActorId -> ActorRole -> Either AppError (Committed ())
changeActorRole env state actor role =
    runActor env state (ChangeActorRole actor role)


retireActor
    :: CommandEnv -> BookState -> ActorId -> Reason -> Either AppError (Committed ())
retireActor env state actor reason =
    runActor env state (RetireActor actor reason)


changeApprovalPolicy
    :: CommandEnv -> BookState -> ApprovalPolicy -> Either AppError (Committed ())
changeApprovalPolicy env state policy =
    runActor env state (ChangeApprovalPolicy policy)


signInActor
    :: CommandEnv
    -> BookState
    -> SessionTerms
    -> PasskeyAssertion 'SessionPurpose
    -> Either AppError (Committed ())
signInActor env state terms assertion =
    runActor env state (SignIn terms assertion)


signInActorByApproval
    :: CommandEnv -> BookState -> SessionTerms -> CredentialId -> Either AppError (Committed ())
signInActorByApproval env state terms credential =
    runActor env state (SignInByApproval terms credential)


signOutActor
    :: CommandEnv -> BookState -> SessionId -> Either AppError (Committed ())
signOutActor env state session =
    runActor env state (SignOut session)
