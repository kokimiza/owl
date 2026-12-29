-- | 端末の失効（FR-MEM-003・004・005）。鍵の更新の記録と同じ Tx に入る。
module Application.Command.Membership.RevokePeer
    ( revokePeer
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Application.Port.Membership.RevokePeer
import Domain.Book (BookCommand (..), BookState, bookMembership)
import Domain.Membership
    ( MembershipCommand (..)
    , MembershipContext (..)
    , membershipEpoch
    )


revokePeer
    :: CommandEnv -> BookState -> RevokePeerRequest -> Either AppError (Committed RevokePeerResponse)
revokePeer env state request = do
    let
        context = MembershipContext (envPeer env) (envRecordedAt env) False
    committed <-
        commitCommands
            env
            state
            ( WriteMembership
                context
                ( RevokePeer
                    (revokePeerId request)
                    (revokeReason request)
                    (revokeTrustedUntil request)
                    (revokeNewKeyVersion request)
                )
                :| []
            )
    pure (respond committed (RevokePeerResponse . membershipEpoch . bookMembership))
