{- | 記録を書く者が、どの主体の、どの権限を使ったと書くか（eyrie の設計書 8.11）。

使ったと書いた権限が後で失効すると、並行した記録は境界の外になる。要らない権限まで書くと、関係のない失効で記録が除外される。
だから、足りる組のうち、最も少ないものを選ぶ。足りるかどうかは、受け取った記録を確かめるのと同じ規則で決める。
-}
module Domain.Book.Step.Claiming
    ( Claim (..)
    , claimAs
    , leastUses
    )
where

import Data.List (sortOn, subsequences)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (listToMaybe)

import Data.List.NonEmpty qualified as NE
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Domain.Actor.Approval (ActorClaim (..))
import Domain.Actor.Registry (ActorId, CredentialId, InvitationId, PasskeyEvidence (..))
import Domain.Authority
import Domain.Authority.Recorded (Name (..), Unmatched (..), standingAs)
import Domain.Book.Step.Directory (Directory)
import Domain.Book.Step.Entitlement
import Domain.Book.Step.Refusal
import Domain.Book.Step.Standpoint
import Domain.Event (DomainEvent)
import Domain.Membership (PeerId)
import Domain.Shared.Actor (Actor (..))


-- | 書く端末の登録と、名乗りから必ず使うものと、要るときだけ使うもの。
data Claim p = Claim {
    author :: p
    , certain :: Uses p
    , optional :: [(p, Permission)]
    }
    deriving stock (Eq, Show)


{- | 端末と名乗りから決める。@begunWith@ は、サインインを始めたパスキー。

登録した利用者として書くなら、確かめられていなくても、その利用者に頼ると書く。外された利用者の名前の記録が、並行して入らない。
-}
claimAs
    :: Ord p
    => Standing p
    -> PeerId
    -> Actor
    -> Maybe CredentialId
    -> Maybe (ActorId, InvitationId)
    -- ^ 招待で参加するなら、その利用者と招待
    -> Either Unmatched (Claim p)
claimAs now device actor begunWith invited = do
    self' <- one (DeviceName device)
    (sure, more) <- case actor of
        User (Registered p) -> (\person -> ([(person, Set.empty)], [])) <$> one (PersonName p)
        User (SignedIn p s) -> do
            person <- one (PersonName p)
            session <- one (SessionName s)
            begun <- traverse (one . PasskeyName) begunWith
            pure
                ( [ (person, Set.singleton (PersonOf p))
                  , (session, Set.singleton (SessionOf p device s))
                  ]
                    <> [(key, Set.empty) | Just key <- [begun]]
                , []
                )
        User (Approved p evidence) -> do
            person <- one (PersonName p)
            key <- one (PasskeyName (evidenceCredential evidence))
            pure
                (
                    [ (person, Set.singleton (PersonOf p))
                    , (key, Set.singleton (PasskeyOf p (evidenceCredential evidence)))
                    ]
                , [(person, Approve) | holds person Approve]
                )
        _ -> Right ([], [])
    invitation <- case invited of
        Nothing -> pure []
        Just (person, invitationId) ->
            (\principal -> [(principal, InvitedAs person invitationId)])
                <$> one (InvitationName invitationId)
    pure
        Claim {
            author = self'
            , certain = Map.fromListWith Set.union ((self', Set.singleton (DeviceOf device)) : sure)
            , optional =
                [(self', permission) | permission <- [Write, Manage], holds self' permission]
                    <> more
                    <> invitation
                    <> [(waiver, Unattended) | waiver <- take 1 (standingAs now WaiverName)]
            }
    where
        one name = maybe (Left (NotStanding name)) Right (listToMaybe (standingAs now name))
        holds p permission = any (Set.member permission) (Map.lookup p (active now))


-- | 足りる組のうち、最も少ないもの。どれでも足りなければ、すべてを使っても足りない理由。
leastUses
    :: Ord c
    => (Uses (Enrolled c) -> Standpoint c)
    -> [DomainEvent]
    -> Directory c
    -> Claim (Enrolled c)
    -> Either Refusal (Uses (Enrolled c))
leastUses standpoint events directory claim = go (least :| fuller)
    where
        least = certain claim
        fuller =
            [ Map.unionWith
                Set.union
                (certain claim)
                (Map.fromListWith Set.union [(p, Set.singleton x) | (p, x) <- some])
            | some <- drop 1 (sortOn length (subsequences (optional claim)))
            ]
        go (uses' :| others) = case (sufficient uses', NE.nonEmpty others) of
            (Right (), _) -> Right uses'
            (Left _, Just rest) -> go rest
            (Left refusal, Nothing) -> Left refusal
        sufficient uses' = checkEntitlement at events directory *> checkAuthority at
            where
                at = standpoint uses'
