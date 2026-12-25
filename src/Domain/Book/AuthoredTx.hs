-- | 書いた端末と Epoch の分かる Tx と、それを記録する権限（設計書 6.22.2・6.22.3）。
module Domain.Book.AuthoredTx
    ( AuthoredTx (..)
    , authoredId
    , AuthorRefusal (..)
    , judgeAuthor
    , judgeAuthorship
    , isMembershipAuthorized
    )
where

import Control.Monad (unless)
import Data.List.NonEmpty (nonEmpty)
import Data.Set (Set)

import Domain.Book.Transaction (TxHeader (..), TxLink (..))
import Domain.Event (DomainEvent (..))
import Domain.Membership
import Domain.Shared.Epoch (Epoch)
import Domain.Shared.Id (Id, Kind (KTx))


data AuthoredTx = AuthoredTx {
    authoredHeader :: TxHeader
    , authoredParents :: Set (Id 'KTx)
    , authoredBy :: PeerId
    -- ^ 書いて署名した端末
    , authoredEpoch :: Epoch
    -- ^ 書いた端末が名乗る Epoch。端末が選べる値で、それだけでは時期の証拠にならない
    , authoredEvents :: [DomainEvent]
    }
    deriving stock (Eq, Show)


authoredId :: AuthoredTx -> Id 'KTx
authoredId = txId . authoredHeader


-- | 書いた端末を認められない理由。
data AuthorRefusal
    = -- | まだ知らない Epoch。Membership の変更が後から届くことがある
      EpochNotReached
    | -- | その Epoch に有効な構成員でない
      NotAMember
    | -- | 構成員だが、この記録の権限がない
      NotPermitted
    deriving stock (Eq, Show)


-- | 名乗る Epoch に、その端末が有効な構成員だったか。組織がない帳簿は構成員を問わない。
judgeAuthor :: MembershipState -> PeerId -> Epoch -> Either AuthorRefusal ()
judgeAuthor membership peer epoch
    | null (membershipOrganization membership) = Right ()
    | epoch > membershipEpoch membership = Left EpochNotReached
    | null (validAt peer epoch membership) = Left NotAMember
    | otherwise = Right ()


-- | Tx を書いた端末に、その記録の権限があったか。統合 Tx は判断を含まないので、どの端末のものでも受け入れる。
judgeAuthorship :: MembershipState -> AuthoredTx -> Either AuthorRefusal ()
judgeAuthorship membership tx = case txLink (authoredHeader tx) of
    Merges _ _ -> Right ()
    _ -> do
        judgeAuthor membership (authoredBy tx) (authoredEpoch tx)
        unless (null (membershipOrganization membership) || isPermitted) (Left NotPermitted)
    where
        isPermitted = hasPermissionAt (authoredBy tx) (requiredPermission tx) (authoredEpoch tx) membership


-- | この Tx を記録するのに要る権限。Membership だけを変える Tx は、記帳ではなく構成員の管理とみなす。
requiredPermission :: AuthoredTx -> Permission
requiredPermission tx = case nonEmpty (authoredEvents tx) of
    Just events | all isMembership events -> ManageMembership
    _ -> WriteAccounting
    where
        isMembership = \case
            MembershipEvent _ -> True
            _ -> False


{- | Membership の変更を、書いた端末が行えるか（FR-MEM-005）。変更は、その Tx の Epoch で ManageMembership を持っていた端末の
署名でなければならない。組織の作成は最初の Tx にだけ現れ、復旧は Organization Root 鍵の署名で示す。
-}
isMembershipAuthorized :: MembershipState -> AuthoredTx -> Bool
isMembershipAuthorized membership tx = and [isAuthorized event | MembershipEvent event <- authoredEvents tx]
    where
        epoch = authoredEpoch tx
        isReached = epoch <= membershipEpoch membership
        isAuthorized = \case
            OrganizationCreated {} -> null (membershipOrganization membership)
            OwnerRecovered peer signing exchange signature ->
                verifyOwnerRecovery membership peer signing exchange signature
            DataKeyRotated _ -> isReached && not (null (validAt (authoredBy tx) epoch membership))
            _ -> isReached && hasPermissionAt (authoredBy tx) ManageMembership epoch membership
