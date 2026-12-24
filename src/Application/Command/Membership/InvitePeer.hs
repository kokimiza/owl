-- | 端末の招待の発行（FR-MEM-001、6.22.4）。招待の秘密は記録せず、ハッシュだけを残す。
module Application.Command.Membership.InvitePeer
    ( invitePeer
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Application.Port.Membership.InvitePeer
import Domain.Book (BookCommand (..), BookState)
import Domain.Membership (MembershipCommand (..), MembershipContext (..))


invitePeer
    :: CommandEnv -> BookState -> InvitePeerRequest -> Either AppError (Committed InvitePeerResponse)
invitePeer env state request = do
    let
        context = MembershipContext (envPeer env) (envRecordedAt env) False
        invite = freshId 1 env
    committed <-
        commitCommands
            env
            state
            ( WriteMembership
                context
                (InvitePeer invite (inviteExpiresAt request) (inviteSecretHash request))
                :| []
            )
    pure (InvitePeerResponse invite <$ committed)
