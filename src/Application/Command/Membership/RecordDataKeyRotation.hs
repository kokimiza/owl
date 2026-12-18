-- | データ暗号化鍵の更新の記録（9.8.4）。鍵そのものは記録しない。
module Application.Command.Membership.RecordDataKeyRotation
    ( recordDataKeyRotation
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Application.Port.Membership.RecordDataKeyRotation
import Domain.Book (BookCommand (..), BookState, bookMembership)
import Domain.Membership
    ( MembershipCommand (..)
    , MembershipContext (..)
    , membershipDataKeyVersion
    )


recordDataKeyRotation
    :: CommandEnv
    -> BookState
    -> RecordDataKeyRotationRequest
    -> Either AppError (Committed RecordDataKeyRotationResponse)
recordDataKeyRotation env state request = do
    let
        context = MembershipContext (envPeer env) (envRecordedAt env) False
    committed <-
        commitCommands
            env
            state
            (WriteMembership context (RecordDataKeyRotation (rotationNewVersion request)) :| [])
    pure
        ( respond
            committed
            (RecordDataKeyRotationResponse . membershipDataKeyVersion . bookMembership)
        )
