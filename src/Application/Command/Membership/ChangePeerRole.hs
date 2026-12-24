-- | 端末の役割の変更（FR-MEM-002・005）。次の Epoch から効く。
module Application.Command.Membership.ChangePeerRole
    ( changePeerRole
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Application.Port.Membership.ChangePeerRole
import Domain.Book (BookCommand (..), BookState, bookMembership)
import Domain.Membership
    ( MembershipCommand (..)
    , MembershipContext (..)
    , membershipEpoch
    )


changePeerRole
    :: CommandEnv
    -> BookState
    -> ChangePeerRoleRequest
    -> Either AppError (Committed ChangePeerRoleResponse)
changePeerRole env state request = do
    let
        context = MembershipContext (envPeer env) (envRecordedAt env) False
    committed <-
        commitCommands
            env
            state
            (WriteMembership context (ChangePeerRole (changePeer request) (changeRole request)) :| [])
    pure (respond committed (ChangePeerRoleResponse . membershipEpoch . bookMembership))
