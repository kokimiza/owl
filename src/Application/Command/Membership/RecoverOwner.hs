-- | Organization Root 鍵による Owner の復旧（9.8.5）。既存の構成員はすべて失効する。
module Application.Command.Membership.RecoverOwner
    ( recoverOwner
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Application.Port.Membership.RecoverOwner
import Domain.Book (BookCommand (..), BookState, bookMembership)
import Domain.Membership
    ( MembershipCommand (..)
    , MembershipContext (..)
    , membershipEpoch
    )


recoverOwner
    :: CommandEnv
    -> BookState
    -> RecoverOwnerRequest
    -> Either AppError (Committed RecoverOwnerResponse)
recoverOwner env state request = do
    let
        context = MembershipContext (envPeer env) (envRecordedAt env) False
    committed <-
        commitCommands
            env
            state
            ( WriteMembership
                context
                ( RecoverOwner
                    (recoverPeer request)
                    (recoverSigningKey request)
                    (recoverExchangeKey request)
                    (recoverSignature request)
                )
                :| []
            )
    pure (respond committed (RecoverOwnerResponse . membershipEpoch . bookMembership))
