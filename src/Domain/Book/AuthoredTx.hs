-- | 書いた端末と Epoch の分かる Tx と、それを記録する権限（設計書 6.22.2・6.22.3）。
module Domain.Book.AuthoredTx
    ( AuthoredTx (..)
    , authoredId
    , AuthorRefusal (..)
    , judgeAuthor
    , judgeAuthorship
    , requiredPermissions
    , isMembershipAuthorized
    )
where

import Control.Monad (unless)
import Data.Set (Set)

import Domain.Actor.Registry (ActorEvent (..))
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
    -- ^ 書いた端末が名乗る Epoch。祖先の Epoch でなければ断るが、古い祖先は選べるので、時期の証拠にはならない
    , authoredEvents :: [DomainEvent]
    }
    deriving stock (Eq, Show)


authoredId :: AuthoredTx -> Id 'KTx
authoredId = txId . authoredHeader


-- | 書いた端末を認められない理由。
data AuthorRefusal
    = -- | まだ知らない Epoch。Membership の変更が後から届くことがある
      EpochNotReached
    | -- | 祖先が知っている構成員の変更より前の Epoch を名乗る。正しい端末は、祖先の Epoch をそのまま書く
      EpochOutdated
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
    _
        | isRecovery tx ->
            unless (authoredEpoch tx <= membershipEpoch membership) (Left EpochNotReached) *> namesItsOwn
    _ -> do
        judgeAuthor membership (authoredBy tx) (authoredEpoch tx)
        namesItsOwn
        unless (null (membershipOrganization membership) || isPermitted) (Left NotPermitted)
    where
        -- 古い Epoch を名乗れると、知っている失効や引き下げの前の権限で書ける
        namesItsOwn =
            unless
                (null (membershipOrganization membership) || authoredEpoch tx == membershipEpoch membership)
                (Left EpochOutdated)
        isPermitted = all isHeld (requiredPermissions tx)
        isHeld permission = hasPermissionAt (authoredBy tx) permission (authoredEpoch tx) membership


{- | Organization Root 鍵による復旧だけの記録か。新しい Owner の端末は、この記録で初めて構成員になるので、書いた時点では構成員でない。
権限は Root 鍵の署名で示し、'isMembershipAuthorized' が確かめる。

書いた端末が、復旧で登録される端末でなければならない。Root 鍵の署名は記録から写せるので、ほかの端末が使うと、自分のパスキーで
利用者を作り直せる。同じ記録に入れてよいのは、パスキーの作り直しだけ（6.25.8）。
-}
isRecovery :: AuthoredTx -> Bool
isRecovery tx = case [peer | MembershipEvent (OwnerRecovered peer _ _ _ _) <- authoredEvents tx] of
    [peer] -> peer == authoredBy tx && all isPartOfRecovery (authoredEvents tx)
    _ -> False
    where
        isPartOfRecovery = \case
            MembershipEvent OwnerRecovered {} -> True
            ActorEvent (ActorCredentialsReset _ _) -> True
            ActorEvent (CredentialAdded _ _) -> True
            _ -> False


{- | この Tx を記録するのに要る権限。Membership だけを変える Tx は、記帳ではなく構成員の管理とみなす。

記帳に混ぜた Membership の変更にも、構成員の管理の権限が要る。組織の作成と復旧の権限は、書いた端末ではなく Root 鍵で示すので、
記帳に混ざっていれば 'isMembershipAuthorized' に任せる。
-}
requiredPermissions :: AuthoredTx -> [Permission]
requiredPermissions tx =
    [ManageMembership | isMembershipOnly || any isManagement events]
        <> [WriteAccounting | not isMembershipOnly]
    where
        events = authoredEvents tx
        isMembershipOnly = not (null events) && all isMembership events
        isMembership = \case
            MembershipEvent _ -> True
            _ -> False
        isManagement = \case
            MembershipEvent OrganizationCreated {} -> False
            MembershipEvent OwnerRecovered {} -> False
            MembershipEvent _ -> True
            _ -> False


{- | Membership の変更を、書いた端末が行えるか（FR-MEM-005）。変更は、祖先の Epoch で ManageMembership を持つ端末の
署名でなければならない。鍵の版は一つずつ進める（飛ばせると、版を使い切らせられる）。
組織の作成は最初の Tx にだけ現れ、復旧は Organization Root 鍵の署名で示す。
-}
isMembershipAuthorized :: MembershipState -> AuthoredTx -> Bool
isMembershipAuthorized membership tx = and [isAuthorized event | MembershipEvent event <- authoredEvents tx]
    where
        epoch = authoredEpoch tx
        isManager =
            epoch == membershipEpoch membership
                && hasPermissionAt (authoredBy tx) ManageMembership epoch membership
        isAuthorized = \case
            OrganizationCreated {} -> null (membershipOrganization membership)
            OwnerRecovered peer signing exchange root signature ->
                verifyOwnerRecovery membership peer signing exchange root signature
            DataKeyRotated version -> isManager && version == membershipDataKeyVersion membership + 1
            _ -> isManager
