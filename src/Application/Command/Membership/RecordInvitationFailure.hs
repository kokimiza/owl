-- | 招待の失敗の記録（9.10.3）。上限に達した招待は無効になる。
module Application.Command.Membership.RecordInvitationFailure
    ( recordInvitationFailure
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Application.Port.Membership.RecordInvitationFailure
import Domain.Book (BookCommand (..), BookState)
import Domain.Membership (MembershipCommand (..), MembershipContext (..))


recordInvitationFailure
    :: CommandEnv
    -> BookState
    -> RecordInvitationFailureRequest
    -> Either AppError (Committed ())
recordInvitationFailure env state request = do
    let
        context = MembershipContext (envPeer env) (envRecordedAt env) False
    commitCommands
        env
        state
        (WriteMembership context (RecordInvitationFailure (failureInvite request)) :| [])
