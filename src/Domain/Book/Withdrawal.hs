{- | 権限を取り上げる変更（設計書 6.22.3 の MB3・MB7）。

端末の失効・利用者の停止のように、取り消せず、取り上げる側に倒す変更を見分ける。並行する系列を解決で外しても効き続け、
境界（'Domain.Book.Revocation'）の外の端末が書いたものでも、書いた時点の権限があれば受け入れる。
-}
module Domain.Book.Withdrawal
    ( isWithdrawal
    , isWithdrawalOnly
    , retainWithdrawals
    )
where

import Data.Set qualified as Set

import Domain.Actor.Registry (ActorEvent (..), ApprovalPolicy (..))
import Domain.Book.State (BookState, applyEvent, bookMembership)
import Domain.Event (DomainEvent (..))
import Domain.Membership hiding (applyEvent)

import Domain.Actor.Registry qualified as Registry


-- | その帳簿の上で、権限を取り上げる変更か。権限を増やす変更・登録・招待は当たらない。
isWithdrawal :: BookState -> DomainEvent -> Bool
isWithdrawal state = \case
    MembershipEvent event -> case event of
        PeerRevoked _ _ _ -> True
        OwnerRecovered {} -> True
        DataKeyRotated _ -> True
        PeerRoleChanged peer role ->
            maybe
                False
                ((rolePermissions role `Set.isProperSubsetOf`) . memberPermissions)
                (currentMember peer (bookMembership state))
        _ -> False
    ActorEvent event -> case event of
        ActorRetired _ _ -> True
        CredentialRevoked {} -> True
        ActorCredentialsReset _ _ -> True
        ActorInvitationWithdrawn _ _ -> True
        ActorSignedOut _ -> True
        ActorRoleChanged _ role -> role == Registry.Member
        ApprovalPolicyChanged policy -> policy == ApprovalRequired
        _ -> False
    _ -> False


{- | 記録のすべてが、端末の権限を取り上げる変更か。鍵の更新だけの記録は、取り上げる相手がいないので当たらない。
利用者の変更は承認を伴い、端末の境界だけでは決められないので、含んでいれば当たらない。
-}
isWithdrawalOnly :: BookState -> [DomainEvent] -> Bool
isWithdrawalOnly state events = any isFromPeer events && all isPeerWithdrawal events
    where
        isPeerWithdrawal event = isWithdrawal state event && isMembership event
        isFromPeer = \case
            MembershipEvent (PeerRevoked _ _ _) -> True
            MembershipEvent (PeerRoleChanged _ _) -> True
            _ -> False
        isMembership = \case
            MembershipEvent _ -> True
            _ -> False


-- | 解決で外した記録のうち、権限を取り上げる変更だけを反映する。
retainWithdrawals :: BookState -> [DomainEvent] -> BookState
retainWithdrawals = foldl' \state event ->
    if isWithdrawal state event then applyEvent state event else state
