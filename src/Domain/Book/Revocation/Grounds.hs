{- | 受け取った記録を書いた権限が、どの記録に由来するか（設計書 6.22.2）。

由来は、その記録の祖先だけから求める。端末ごとに一つの答えを持つと、並行する系列での役割の変更が、前から正当に持っていた権限まで
疑わせ、その端末が書いた失効を無効にできる。
-}
module Domain.Book.Revocation.Grounds
    ( Grounds
    , groundsOf
    , isGrounded
    , reliantOnCandidates
    , originsOf
    , grantorsOf
    , reachable
    , childrenOf
    )
where

import Data.Map.Strict (Map)
import Data.Set (Set)

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Domain.Book.AuthoredTx
import Domain.Event (DomainEvent (..))
import Domain.Membership (MembershipEvent (..), PeerId, Permission, rolePermissions)
import Domain.Shared.Id (Id, Kind (KTx))

import Domain.Membership qualified as Membership


{- | 今回の候補が与えた権限で書いた候補と、使った権限ごとの、与えた候補。どれも、その記録の祖先にあるもの。
正本の記録が与え、その後に取り上げられていない権限は、由来を確かめ終えているので含めない。
-}
newtype Grounds = Grounds (Map (Id 'KTx) (Set (Set (Id 'KTx))))


groundsOf :: [AuthoredTx] -> [AuthoredTx] -> Grounds
groundsOf canonical candidates =
    Grounds . Map.fromList $
        [ (authoredId tx, grantors)
        | tx <- candidates
        , let
            grantors =
                Set.fromList
                    [ given
                    | permission <- Set.toList (exercisedBy tx)
                    , given <- [ancestorsAmong tx permission granting]
                    , not (Set.null given)
                    , Set.null (ancestorsAmong tx permission confirmed)
                        || not (Set.null (ancestorsAmong tx permission withdrawing))
                    ]
        , not (Set.null grantors)
        ]
    where
        granting = changesIn grantedBy candidates
        confirmed = changesIn grantedBy canonical
        withdrawing = changesIn withdrawnBy (canonical <> candidates)
        -- 権限ごとの、それを変えた記録と、その子孫
        changesIn changedBy txs =
            Map.fromListWith
                (<>)
                [ (permission, Map.singleton (authoredId tx) (reachable children [authoredId tx]))
                | tx <- txs
                , permission <- concatMap changedBy (authoredEvents tx)
                ]
        ancestorsAmong tx permission =
            Map.keysSet . Map.filter (Set.member (authoredId tx)) . Map.findWithDefault Map.empty permission
        children = childrenOf (canonical <> candidates)


-- | 使った権限のすべてに、信頼できる由来が一つはあるか。
isGrounded :: Grounds -> (Id 'KTx -> Bool) -> Id 'KTx -> Bool
isGrounded grounds isSound = all (any isSound) . grantorsOf grounds


reliantOnCandidates :: Grounds -> Set (Id 'KTx)
reliantOnCandidates (Grounds grounds) = Map.keysSet grounds


grantorsOf :: Grounds -> Id 'KTx -> Set (Set (Id 'KTx))
grantorsOf (Grounds grounds) i = Map.findWithDefault Set.empty i grounds


-- | 由来となった候補。与えた端末の権限の由来も含む。
originsOf :: Grounds -> Set (Set (Id 'KTx)) -> Set (Id 'KTx)
originsOf grounds = go Set.empty . Set.unions
    where
        go seen new
            | Set.null new = seen
            | otherwise = go known (foldMap (Set.unions . grantorsOf grounds) new `Set.difference` known)
            where
                known = seen <> new


{- | Tx を書くのに使った、書いた端末の権限。組織の作成と Owner の復旧は、端末の権限ではなく Organization Root 鍵による
（6.22.3 の MB2、9.8.5）。
-}
exercisedBy :: AuthoredTx -> Set (PeerId, Permission)
exercisedBy tx
    | any isRooted (authoredEvents tx) = Set.empty
    | otherwise = Set.fromList (map (authoredBy tx,) (requiredPermissions tx))
    where
        isRooted = \case
            MembershipEvent OrganizationCreated {} -> True
            MembershipEvent OwnerRecovered {} -> True
            _ -> False


grantedBy :: DomainEvent -> [(PeerId, Permission)]
grantedBy = \case
    MembershipEvent (PeerAdded _ peer _ _ role) -> permissionsOf peer role
    MembershipEvent (PeerRoleChanged peer role) -> permissionsOf peer role
    MembershipEvent (OrganizationCreated _ _ peer _ _) -> permissionsOf peer Membership.Owner
    MembershipEvent (OwnerRecovered peer _ _ _ _) -> permissionsOf peer Membership.Owner
    _ -> []
    where
        permissionsOf peer role = map (peer,) (Set.toList (rolePermissions role))


withdrawnBy :: DomainEvent -> [(PeerId, Permission)]
withdrawnBy = \case
    MembershipEvent (PeerRevoked peer _ _) -> map (peer,) [minBound ..]
    MembershipEvent (PeerRoleChanged peer role) ->
        map (peer,) (filter (`Set.notMember` rolePermissions role) [minBound ..])
    _ -> []


childrenOf :: [AuthoredTx] -> Map (Id 'KTx) (Set (Id 'KTx))
childrenOf txs =
    Map.fromListWith
        (<>)
        [ (parent, Set.singleton (authoredId tx))
        | tx <- txs
        , parent <- Set.toList (authoredParents tx)
        ]


-- | たどって到達できる Tx（始点は含めない）。
reachable :: Map (Id 'KTx) (Set (Id 'KTx)) -> [Id 'KTx] -> Set (Id 'KTx)
reachable edges = go Set.empty . concatMap next
    where
        next i = foldMap Set.toList (Map.lookup i edges)
        go seen [] = seen
        go seen (i : rest)
            | i `Set.member` seen = go seen rest
            | otherwise = go (Set.insert i seen) (next i <> rest)
