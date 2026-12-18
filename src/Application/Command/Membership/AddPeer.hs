-- | 招待による端末の登録（FR-MEM-001・005、6.22.4）。秘密の照合はドメインが行い、秘密は Tx に残らない。
module Application.Command.Membership.AddPeer
    ( addPeer
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Application.Port.Membership.AddPeer
import Domain.Book (BookCommand (..), BookState, bookMembership)
import Domain.Membership
    ( MembershipCommand (..)
    , MembershipContext (..)
    , membershipEpoch
    )


addPeer
    :: CommandEnv -> BookState -> AddPeerRequest -> Either AppError (Committed AddPeerResponse)
addPeer env state request = do
    let
        context = MembershipContext (envPeer env) (envRecordedAt env) False
    committed <-
        commitCommands
            env
            state
            ( WriteMembership
                context
                ( AddPeer
                    (addInvite request)
                    (addSecret request)
                    (addPeerId request)
                    (addSigningKey request)
                    (addExchangeKey request)
                    (addRole request)
                )
                :| []
            )
    pure (respond committed (AddPeerResponse . membershipEpoch . bookMembership))
