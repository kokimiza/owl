-- | 構成員（集約の子）。役割は Epoch ごとの履歴として持つ。
module Domain.Membership.Member
    ( MemberRole (..)
    , Permission (..)
    , rolePermissions
    , Member (..)
    , Revocation (..)
    , mkMemberSegment
    , memberRole
    , memberPermissions
    , roleAt
    , newMember
    )
where

import Data.Data (Data)
import Data.Map.Strict (Map)
import Data.Set (Set)
import GHC.Generics (Generic)

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Domain.Membership.Key
import Domain.Shared.Epoch (Epoch (..))
import Domain.Shared.Reason (Reason)


data MemberRole = Owner | Bookkeeper | Viewer
    deriving stock (Bounded, Data, Enum, Eq, Generic, Ord, Show)


data Permission = WriteAccounting | ManageMembership | RetrieveEvidence
    deriving stock (Bounded, Data, Enum, Eq, Generic, Ord, Show)


-- | 役割ごとの権限（FR-MEM-002：必要最小限）。
rolePermissions :: MemberRole -> Set Permission
rolePermissions = \case
    Owner -> Set.fromList [WriteAccounting, ManageMembership, RetrieveEvidence]
    Bookkeeper -> Set.fromList [WriteAccounting, RetrieveEvidence]
    Viewer -> Set.fromList [RetrieveEvidence]


-- | 構成員の一つの登録期間。失効した端末が新しい鍵で戻ると、別の登録期間が増える（MB3）。
data Member = Member {
    memberPeer :: PeerId
    , memberSigningKey :: MemberSigningKey
    , memberExchangeKey :: MemberExchangeKey
    , memberGrantedAt :: Epoch
    , memberRevokedAt :: Maybe (Epoch, Revocation)
    , memberRoles :: Map Epoch MemberRole
    }
    deriving stock (Data, Eq, Generic, Show)


-- | 失効のわけ。
data Revocation
    = -- | 利用者が示した理由
      RevokedFor Reason
    | -- | Owner の復旧による、それまでの端末の失効
      RevokedByRecovery
    | -- | 理由を持たない構成員の一覧から組み立てた失効（保存した一覧は失効の Epoch だけを持つ）
      RevocationUnrecorded
    deriving stock (Data, Eq, Generic, Show)


-- | 登録期間を作る（構成員の一覧から状態を組み立てるときに使う）。
mkMemberSegment
    :: PeerId
    -> MemberSigningKey
    -> MemberExchangeKey
    -> MemberRole
    -> Epoch
    -> Maybe Epoch
    -> Member
mkMemberSegment peer signing exchange role granted revoked =
    Member
        peer
        signing
        exchange
        granted
        ((,RevocationUnrecorded) <$> revoked)
        (Map.singleton granted role)


-- | 現在（最新の登録期間で失効していない）役割。'validAt' で得た構成員では、その Epoch の役割。
memberRole :: Member -> MemberRole
memberRole = snd . Map.findMax . memberRoles


memberPermissions :: Member -> Set Permission
memberPermissions = rolePermissions . memberRole


-- | その Epoch で効いている役割。登録前・失効後は 'Nothing'。
roleAt :: Epoch -> Member -> Maybe MemberRole
roleAt epoch member
    | memberGrantedAt member <= epoch
    , maybe True ((epoch <) . fst) (memberRevokedAt member) =
        snd <$> Map.lookupLE epoch (memberRoles member)
    | otherwise = Nothing


newMember :: PeerId -> MemberSigningKey -> MemberExchangeKey -> MemberRole -> Epoch -> Member
newMember peer signing exchange role epoch =
    Member peer signing exchange epoch Nothing (Map.singleton epoch role)
