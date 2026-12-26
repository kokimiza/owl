{- | 第 1 層：権限（設計書 3.4）。

コミットごとに、その祖先だけから権限の状態を作る。祖先は後から増えないので、一度決まった結果は変わらない。
-}
module Eyrie.Judge.Authority
    ( Authority
    , isActive
    , holds
    , enrolmentOf
    , everyEnrolment
    , activePrincipals
    , MayControl
    , Refusal (..)
    , Standing
    , noStanding
    , extendStanding
    , refusals
    , authorityAt
    , effectiveControls
    )
where

import Data.Foldable (toList)
import Data.IntMap.Strict (IntMap)
import Data.List.NonEmpty (NonEmpty, nonEmpty)
import Data.Map.Strict (Map)
import Data.Set (Set)

import Data.IntMap.Strict qualified as IntMap
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Eyrie.Commit
import Eyrie.History


-- | 有効な登録・失効・縮小の三つの集合。合わせるのは集合の和なので、順にも重なりにもよらない。
data Authority permission = Authority {
    enrolled :: Map Principal (Enrolment permission)
    , revoked :: Set Principal
    , withdrawn :: Map Principal (Set permission)
    }
    deriving stock (Eq, Show)


instance Ord permission => Semigroup (Authority permission) where
    a <> b =
        Authority
            (Map.union (enrolled a) (enrolled b))
            (Set.union (revoked a) (revoked b))
            (Map.unionWith Set.union (withdrawn a) (withdrawn b))


instance Ord permission => Monoid (Authority permission) where
    mempty = Authority Map.empty Set.empty Map.empty


enrolmentOf :: Principal -> Authority permission -> Maybe (Enrolment permission)
enrolmentOf p = Map.lookup p . enrolled


-- | 登録があり、失効していない。
isActive :: Principal -> Authority permission -> Bool
isActive p authority = Map.member p (enrolled authority) && Set.notMember p (revoked authority)


-- | 登録があり、失効しておらず、その権限を与えられていて、取り上げられていない。
holds :: Ord permission => Principal -> permission -> Authority permission -> Bool
holds p permission authority =
    isActive p authority
        && any (Set.member permission . grants) (enrolmentOf p authority)
        && not (any (Set.member permission) (Map.lookup p (withdrawn authority)))


-- | これまでのすべての登録。失効したものを含む。
everyEnrolment :: Authority permission -> Map Principal (Enrolment permission)
everyEnrolment = enrolled


-- | 有効な主体と、いま持っている権限。取り上げられたものは除く。
activePrincipals :: Ord permission => Authority permission -> Map Principal (Set permission)
activePrincipals authority =
    Map.mapWithKey remaining (Map.withoutKeys (enrolled authority) (revoked authority))
    where
        remaining p e = Set.difference (grants e) (Map.findWithDefault Set.empty p (withdrawn authority))


-- | 誰が誰を登録・失効・縮小してよいか。渡すのは、祖先の権限の状態と、コミットの署名の欄だけ。
type MayControl permission = Authority permission -> Signed permission -> Control permission -> Bool


-- | 書いた時点で、書いてよくなかった理由。
data Refusal permission
    = NotActive Principal
    | Lacks Principal (Set permission)
    | -- | イベントの番号
      ControlRefused Int
    deriving stock (Eq, Show)


data Standing permission = Standing {
    authorities :: IntMap (Authority permission)
    , refusals :: IntMap (NonEmpty (Refusal permission))
    , effectiveControls :: IntMap (Map Int (Control permission))
    -- ^ 有効な支配イベント。境界の外になっても効き続ける
    }


noStanding :: Standing permission
noStanding = Standing IntMap.empty IntMap.empty IntMap.empty


-- | そのコミットまでの権限の状態。
authorityAt :: Ord permission => Standing permission -> Number -> Authority permission
authorityAt standing n = IntMap.findWithDefault mempty n (authorities standing)


-- | まだ見ていないコミットの分だけ進める。
extendStanding
    :: Ord permission
    => MayControl permission -> History permission -> Standing permission -> Standing permission
extendStanding mayControl history standing =
    foldl' admit standing [IntMap.size (authorities standing) .. size history - 1]
    where
        admit s n = case (,) <$> idOf history n <*> lineageAt history n of
            Nothing -> s
            Just (i, commit) ->
                let
                    before = case parentNumbers history n of
                        [] -> mempty
                        p : ps -> foldl' (\a q -> merged a (authorityAt s q)) (authorityAt s p) ps
                    controls = controlsOf commit
                    after = foldl' (<>) before (Map.mapWithKey (effectOf . Principal i) controls)
                in
                    case nonEmpty (refusalsOf before commit) of
                        Just reasons ->
                            s {
                                authorities = IntMap.insert n before (authorities s)
                                , refusals = IntMap.insert n reasons (refusals s)
                                }
                        Nothing
                            | Map.null controls -> s {authorities = IntMap.insert n before (authorities s)}
                            | otherwise ->
                                s {
                                    authorities = IntMap.insert n after (authorities s)
                                    , effectiveControls = IntMap.insert n controls (effectiveControls s)
                                    }
        -- 違いがなければ元の値を使い回す
        merged a b = if a == b then a else a <> b
        refusalsOf before = \case
            Root _ _ -> []
            commit -> foldMap (refused before commit) (toList (signedBy commit))
        refused before commit signed =
            foldMap (uncurry (lacking before)) (Map.toList (reliance signed))
                <> [ ControlRefused at
                   | (at, control) <- Map.toList (controlsOf commit)
                   , not (known before control && mayControl before signed control)
                   ]
        lacking before p needed
            | not (isActive p before) = [NotActive p]
            | Set.null missing = []
            | otherwise = [Lacks p missing]
            where
                missing = Set.filter (\permission -> not (holds p permission before)) needed
        known before = \case
            Enrol enrolment -> all (`Map.member` enrolled before) (succeeds enrolment)
            Revoke p -> Map.member p (enrolled before)
            Withdraw p _ -> Map.member p (enrolled before)


effectOf :: Ord permission => Principal -> Control permission -> Authority permission
effectOf self = \case
    Enrol enrolment -> mempty {enrolled = Map.singleton self enrolment}
    Revoke p -> mempty {revoked = Set.singleton p}
    Withdraw p permissions -> mempty {withdrawn = Map.singleton p permissions}
