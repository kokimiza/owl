{- | 復旧コードでのパスキーの追加（eyrie の設計書 11.9）と、承認できる Owner がいなくなった帳簿の立て直し（11.2）。

権限の層は、書いた者が知っていたことだけから、Owner がいないと判断する。並行して別の Owner が現れていることがあるので、当て終えた
記録のすべてで、もう一度確かめる。いれば断る。逆の順では通るので、必ず競合になり、人が選ぶ。
-}
module Domain.Book.Step.Restoration
    ( Roster
    , noRoster
    , enterChanges
    , checkRecovery
    )
where

import Control.Monad (unless, when)
import Data.Map.Strict (Map)
import Data.Set (Set)

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Domain.Actor.Registry (ActorError (..), ActorEvent (..), ActorId, ActorRole (..))
import Domain.Authority
import Domain.Authority.Carried (Carried (..))
import Domain.Book (BookError (..))
import Domain.Book.Step.Refusal
import Domain.Book.Step.Standpoint
import Domain.Event (DomainEvent (..))
import Domain.Membership (MembershipEvent (OwnerRecovered))


-- | 当て終えた記録による、登録と失効と縮小。どの順で当てても同じになる。
data Roster c = Roster {
    granted :: Map (Enrolled c) (Set Permission)
    , taken :: Map (Enrolled c) (Set Permission)
    , stopped :: Set (Enrolled c)
    }
    deriving stock (Eq, Show)


noRoster :: Roster c
noRoster = Roster Map.empty Map.empty Set.empty


-- | 記録に付いている操作を書き入れる。
enterChanges :: Ord c => c -> [Carried (Enrolled c)] -> Roster c -> Roster c
enterChanges from carrying roster = foldl' enter roster (zip [0 ..] (map change carrying))
    where
        enter r (position, one) = case one of
            Enrolling permissions _ _ -> r {granted = Map.insert (Enrolled from position) permissions (granted r)}
            EnrollingSuccessor _ -> r
            Revoking p -> r {stopped = Set.insert p (stopped r)}
            Withdrawing p surplus -> r {taken = Map.insertWith Set.union p surplus (taken r)}
            HandingKey _ _ -> r


{- | 書いた者が知っていた様子に、知らなかった記録の登録と失効を合わせたもの。知っていた主体は、断られた記録による失効も効いて
いる、知っていた様子の方で数える。
-}
inForce :: Ord c => Standing (Enrolled c) -> Roster c -> Map (Enrolled c) (Set Permission)
inForce known roster =
    Map.mapWithKey
        (\p permissions -> Set.difference permissions (Map.findWithDefault Set.empty p (taken roster)))
        ( Map.withoutKeys
            (active known <> Map.withoutKeys (granted roster) (Map.keysSet (enrolled known)))
            (stopped roster)
        )


{- | 復旧コードを使ってパスキーを足す記録が、許された形か。

すでにパスキーを持つ利用者には、前のものをすべて止めるか、復旧そのものと同じ記録でだけ足せる。残したまま足せると、復旧コードを
持つ者が、本人に気付かれにくい形でパスキーを増やせる。
-}
checkRecovery :: Ord c => Standpoint c -> [DomainEvent] -> Roster c -> Either Refusal ()
checkRecovery at events roster = do
    when
        (isByCode && not recovers && any keepsOld (givenIn events))
        (Left (NotAllowed [BookActorError RecoveryNotAuthorized]))
    when (isByCode && not (hasWaiver at)) (checkRestoration at events roster)
    where
        isByCode = uses at Recovery && Set.null (ownersApprovingIn (usedBy at))
        recovers = or [True | MembershipEvent (OwnerRecovered {}) <- events]
        keepsOld a = hasPasskey at a && a `notElem` resetIn events && Set.notMember a (approversIn (usedBy at))


{- | 復旧コードで、一人を Owner に戻す記録か。承認が任意なら、復旧コードで利用者を登録できるので、確かめない。

前のパスキーは、同じ記録ですべて止める。残すと、復旧コードを持つ者が確かめていないパスキーまで、管理を承認できるようになる。
-}
checkRestoration :: Ord c => Standpoint c -> [DomainEvent] -> Roster c -> Either Refusal ()
checkRestoration at events roster =
    unless (null raised && all isOwner given) do
        unless
            ( length raised == 1
                && given == raised
                && all (\a -> not (hasPasskey at a) || a `elem` resetIn events) raised
            )
            (Left (NotAllowed [BookActorError RecoveryNotAuthorized]))
        when (hasUsableOwner (inForce known roster)) (Left OwnerRemains)
    where
        known = standingOf at
        raised =
            [a | ActorEvent (ActorRegistered a _ _) <- events]
                <> [a | ActorEvent (ActorRoleChanged a _) <- events, not (isOwner a)]
        given = givenIn events
        isOwner :: ActorId -> Bool
        isOwner a = permissionsOf (Person a Owner) `elem` active known


givenIn, resetIn :: [DomainEvent] -> [ActorId]
givenIn events = [a | ActorEvent (CredentialAdded a _) <- events]
resetIn events = [a | ActorEvent (ActorCredentialsReset a _) <- events]


hasPasskey :: Standpoint c -> ActorId -> Bool
hasPasskey at a =
    or
        [ a == b | permissions <- Map.elems (active (standingOf at)), PasskeyOf b _ <- Set.toList permissions
        ]


hasWaiver :: Standpoint c -> Bool
hasWaiver = any (Set.member Unattended) . active . standingOf
