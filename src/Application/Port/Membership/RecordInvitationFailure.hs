-- | 招待の失敗の記録（9.10.3）：リクエストとレスポンス（Port）。
module Application.Port.Membership.RecordInvitationFailure
    ( RecordInvitationFailureRequest (..)
    )
where

import Domain.Membership (InviteId)


newtype RecordInvitationFailureRequest = RecordInvitationFailureRequest {
    failureInvite :: InviteId
    }
    deriving stock (Eq, Show)
