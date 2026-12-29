-- | 権限を取り上げる変更の見分けのテスト（設計書 6.22.3 の MB3・MB7）。
module Domain.Book.WithdrawalSpec (spec) where

import Data.Time.Calendar (fromGregorian)
import Data.Time.Clock (UTCTime (..))
import Test.Hspec

import Data.ByteString qualified as BS

import Domain.Actor.Registry (ActorEvent (..), ActorRole (..), ApprovalPolicy (..))
import Domain.Book.State (emptyBookState)
import Domain.Book.Withdrawal
import Domain.Event (DomainEvent (..))
import Domain.Membership (MembershipEvent (..), hashInvitationSecret, mkInvitationSecret)
import Support.Fixtures (assured, mkId, why)

import Domain.Membership qualified as Membership


spec :: Spec
spec = describe "MB3 MB7 6.22.3 権限を取り上げる変更" $ do
    let
        peer = mkId 71
        actor = mkId 72
        withdraws = isWithdrawal emptyBookState
        digest = hashInvitationSecret (assured (mkInvitationSecret (BS.replicate 32 9)))
        invited = MembershipEvent (PeerInvited (mkId 73) peer (UTCTime (fromGregorian 2027 1 1) 0) digest)
    it "counts what stops a device or a user, and what asks for more approval" $
        map
            withdraws
            [ MembershipEvent (PeerRevoked peer why Nothing)
            , MembershipEvent (DataKeyRotated 2)
            , ActorEvent (ActorRetired actor why)
            , ActorEvent (ActorRoleChanged actor Member)
            , ActorEvent (ActorSignedOut (mkId 74))
            , ActorEvent (ApprovalPolicyChanged ApprovalRequired)
            ]
            `shouldBe` replicate 6 True
    it "does not count what registers, raises or loosens" $
        map
            withdraws
            [ invited
            , ActorEvent (ActorRegistered actor "登録" Owner)
            , ActorEvent (ActorRoleChanged actor Owner)
            , ActorEvent (ApprovalPolicyChanged ApprovalOptional)
            , -- 構成員でない端末の役割は下げられない
              MembershipEvent (PeerRoleChanged peer Membership.Viewer)
            ]
            `shouldBe` replicate 5 False
    it "takes a record as one that only withdraws from devices when every change in it does" $ do
        let
            only = isWithdrawalOnly emptyBookState
            revoking = MembershipEvent (PeerRevoked peer why Nothing)
            rotating = MembershipEvent (DataKeyRotated 2)
        map only [[revoking], [revoking, rotating]] `shouldBe` [True, True]
        map only [[], [rotating], [revoking, invited], [revoking, ActorEvent (ActorRetired actor why)]]
            `shouldBe` replicate 4 False
