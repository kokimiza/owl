-- | Membership の集約の状態と、その中の検索。
module Domain.Membership.State
    ( InviteOutcome (..)
    , Invite (..)
    , Organization (..)
    , MembershipState (..)
    , emptyMembership
    , membershipFromSegments
    , membershipOrganization
    , membershipEpoch
    , advanceEpoch
    , membershipDataKeyVersion
    , findAllMembers
    , currentMember
    , segmentsOf
    , validAt
    , hasPermissionAt
    , findInvite
    , maxInvitationFailures
    )
where

import Data.Data (Data)
import Data.Foldable (find)
import Data.Map.Strict (Map)
import Data.Maybe (isJust, isNothing)
import Data.Time.Clock (UTCTime)
import Data.Word (Word32)
import GHC.Generics (Generic)

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Domain.Membership.Key
import Domain.Membership.Member
import Domain.Shared.Digest (Digest, HashPurpose (PeerInvitationPurpose))
import Domain.Shared.Epoch (Epoch (..), nextEpoch)


data InviteOutcome
    = -- | 未使用。失敗した試行の回数を持つ
      InvitePending Int
    | -- | 使用済み（登録された端末）
      InviteUsed PeerId
    | -- | 失敗の上限に達して無効
      InviteInvalidated
    deriving stock (Data, Eq, Generic, Show)


data Invite = Invite {
    inviteIdOf :: InviteId
    , inviteInviter :: PeerId
    , inviteExpiresAt :: UTCTime
    , inviteSecretHash :: Digest 'PeerInvitationPurpose
    , inviteOutcome :: InviteOutcome
    }
    deriving stock (Data, Eq, Generic, Show)


data Organization = Organization {
    organizationId :: !OrganizationId
    , organizationRoot :: !OrganizationRootKey
    , organizationEpoch :: !Epoch
    , organizationMembers :: !(Map PeerId [Member])
    , organizationInvites :: !(Map InviteId Invite)
    , organizationDataKeyVersion :: !Word32
    }
    deriving stock (Data, Eq, Generic, Show)


newtype MembershipState = MembershipState {membershipOrg :: Maybe Organization}
    deriving stock (Data, Eq, Generic, Show)


emptyMembership :: MembershipState
emptyMembership = MembershipState Nothing


{- | 構成員の一覧から状態を組み立てる。Root 鍵は含まないので、復旧の検証には使えない。
ペアリングで受け取った一覧から、包装した端末の権限と署名を確かめるためだけに使う。
-}
membershipFromSegments
    :: OrganizationId -> OrganizationRootKey -> Epoch -> Word32 -> [Member] -> MembershipState
membershipFromSegments org root epoch version members =
    MembershipState
        ( Just
            Organization {
                organizationId = org
                , organizationRoot = root
                , organizationEpoch = epoch
                , organizationMembers =
                    Map.fromListWith (\new old -> old <> new) [(memberPeer m, [m]) | m <- members]
                , organizationInvites = Map.empty
                , organizationDataKeyVersion = version
                }
        )


membershipOrganization :: MembershipState -> Maybe OrganizationId
membershipOrganization = fmap organizationId . membershipOrg


-- | 現在の Epoch。組織がまだなければ、既存の帳簿の Tx と同じ 1。
membershipEpoch :: MembershipState -> Epoch
membershipEpoch = maybe (Epoch 1) organizationEpoch . membershipOrg


{- | Epoch を一つ進める。利用者の登録簿（6.25）の変更のように、Membership 自体は
変わらないが構成の版が進むときに使う（同じ Epoch を共有する）。
-}
advanceEpoch :: MembershipState -> MembershipState
advanceEpoch state = MembershipState (advance <$> membershipOrg state)
    where
        advance org = org {organizationEpoch = nextEpoch (organizationEpoch org)}


-- | データ暗号化鍵の現在の版（失効・鍵の更新で増える。9.8.4）。
membershipDataKeyVersion :: MembershipState -> Word32
membershipDataKeyVersion = maybe 1 organizationDataKeyVersion . membershipOrg


-- | すべての登録期間（失効済みを含む。端末 ID・登録 Epoch の順）。
findAllMembers :: MembershipState -> [Member]
findAllMembers = maybe [] (concatMap snd . Map.toAscList . organizationMembers) . membershipOrg


-- | 現在有効な構成員（失効していない最新の登録期間）。
currentMember :: PeerId -> MembershipState -> Maybe Member
currentMember peer state =
    find (isNothing . memberRevokedAt) (segmentsOf peer state)


segmentsOf :: PeerId -> MembershipState -> [Member]
segmentsOf peer = maybe [] (Map.findWithDefault [] peer . organizationMembers) . membershipOrg


{- | その Epoch で有効だった構成員（6.22.2）。役割はその Epoch のものに寄せて返す。
失効の Epoch より前の Tx は有効、失効の Epoch 以降は無効。
-}
validAt :: PeerId -> Epoch -> MembershipState -> Maybe Member
validAt peer epoch state = do
    member <- find (isJust . roleAt epoch) (segmentsOf peer state)
    role <- roleAt epoch member
    pure member {memberRoles = Map.singleton epoch role}


hasPermissionAt :: PeerId -> Permission -> Epoch -> MembershipState -> Bool
hasPermissionAt peer permission epoch state =
    maybe False (Set.member permission . memberPermissions) (validAt peer epoch state)


findInvite :: InviteId -> MembershipState -> Maybe Invite
findInvite invite = (Map.lookup invite . organizationInvites) <=< membershipOrg
    where
        (<=<) f g x = g x >>= f


-- | 招待の失敗の上限（9.10.3）。達したら招待は無効になる。
maxInvitationFailures :: Int
maxInvitationFailures = 5
