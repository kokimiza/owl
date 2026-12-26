{- | 第 2 層：境界（設計書 3.5）。

失効・縮小された主体のコミットは、その失効・縮小の__すべて__の祖先にあるか、別の著者が裏書きしたときだけ受け入れる。
見るのは、履歴の形と第 1 層の結果だけである。
-}
module Eyrie.Judge.Boundary (Boundary, Limits (..), judgeBoundary) where

import Data.Foldable (toList)
import Data.IntMap.Strict (IntMap)
import Data.IntSet (IntSet)
import Data.List.NonEmpty (NonEmpty, nonEmpty)
import Data.Map.Strict (Map)
import Data.Set (Set)

import Data.IntMap.Lazy qualified as Lazy
import Data.IntMap.Strict qualified as IntMap
import Data.IntSet qualified as IntSet
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Eyrie.Commit
import Eyrie.History
import Eyrie.Judge.Authority


-- | 境界の外になったコミットと、その原因の失効・縮小。
type Boundary = IntMap (NonEmpty CommitId)


-- | 有効な登録。
data Admission permission = Admission {
    admittedIn :: Number
    , admitted :: Principal
    , vouchers :: Map Principal (Set permission)
    -- ^ 登録したコミットが頼った主体と、要った権限
    , predecessor :: Maybe Principal
    }


-- | ある主体に効く失効（または縮小）のコミットの番号。空なら、信頼を失っていない。
type Cuts key = Map key IntSet


data Limits = Limits {
    boundary :: Boundary
    , distrusted :: Cuts Principal
    -- ^ 信頼を失った主体。失効したものをすべて含む
    }


noLimits :: Limits
noLimits = Limits IntMap.empty Map.empty


judgeBoundary :: Ord permission => History permission -> Standing permission -> Limits
judgeBoundary history standing
    | null revocations && null withdrawals = noLimits
    | otherwise = Limits (foldl' settle IntMap.empty [0 .. size history - 1]) distrusted
    where
        controls =
            [ (n, i, at, control)
            | (n, cs) <- IntMap.toList (effectiveControls standing)
            , Just i <- [idOf history n]
            , (at, control) <- Map.toList cs
            ]
        revocations = [(p, IntSet.singleton n) | (n, _, _, Revoke p) <- controls]
        withdrawals =
            [ ((p, permission), IntSet.singleton n)
            | (n, _, _, Withdraw p ps) <- controls
            , permission <- Set.toList ps
            ]
        admissions =
            [ Admission
                n
                (Principal i at)
                (foldMap reliance (signedBy =<< lineageAt history n))
                old
            | (n, i, at, control) <- controls
            , Just old <- [enrolling control]
            ]
        enrolling = \case
            Enrol enrolment -> Just (succeeds enrolment)
            EnrolForOneUse _ -> Just Nothing
            _ -> Nothing

        -- 失効・縮小のコミットごとの、自分を含む祖先
        reach =
            Lazy.fromList
                [(n, ancestors history [n]) | (n, cs) <- IntMap.toList (effectiveControls standing), any cuts cs]
        cuts = \case
            Revoke _ -> True
            Withdraw _ _ -> True
            _ -> False
        outside c = IntSet.filter (\n -> not (any (IntSet.member c) (Lazy.lookup n reach)))

        withdrawnFrom =
            spreadWithdrawals
                knew
                admissions
                (Map.fromListWith IntSet.union withdrawals)
        knew n w = isWithin history w n
        distrusted =
            spreadRevocations knew outside admissions withdrawnFrom (Map.fromListWith IntSet.union revocations)

        origin = originOf admissions
        -- 失効が知っているコミットは境界の内側なので、その主体が後で止められても、裏書きに数え続ける
        trusted n = all (all (IntSet.null . outside n) . (`Map.lookup` distrusted)) . Map.keys
        relianceAt n = foldMap reliance (signedBy =<< lineageAt history n)
        endorsements = endorsementsOf history standing origin trusted
        -- 権限を減らされた主体は信頼を失わないので、その主体に頼るコミットを裏書きから除いて数え直す
        withoutPrincipal =
            Map.fromSet
                ( \o ->
                    endorsementsOf
                        history
                        standing
                        origin
                        (\n relied -> trusted n relied && all ((/= o) . origin) (Map.keys relied))
                )
                (Set.map (origin . fst) (Map.keysSet withdrawnFrom))

        settle found n = case lineageAt history n of
            Nothing -> found
            Just commit
                | Just signed <- signedBy commit -> record (causesOf n signed)
                | otherwise ->
                    record
                        ( Set.unions
                            [ Set.fromList (toList causes) | p <- parentNumbers history n, Just causes <- [IntMap.lookup p found]
                            ]
                        )
            where
                record causes = maybe found (\some -> IntMap.insert n some found) (nonEmpty (Set.toList causes))

        causesOf n signed = Set.unions (revokedCauses : withdrawnCauses)
            where
                self = origin (author signed)
                ids = Set.fromList . foldMap (toList . idOf history) . IntSet.toList
                endorsedIn = any (byAnother self) . IntMap.lookup n
                revokedCauses
                    | endorsedIn endorsements = Set.empty
                    | otherwise =
                        foldMap (\p -> ids (foldMap (outside n) (Map.lookup p distrusted))) (Map.keys (relianceAt n))
                withdrawnCauses =
                    [ ids missing
                    | (p, permissions) <- Map.toList (relianceAt n)
                    , let
                        missing =
                            outside
                                n
                                (IntSet.unions [c | x <- Set.toList permissions, Just c <- [Map.lookup (p, x) withdrawnFrom]])
                    , not (IntSet.null missing)
                    , not (any endorsedIn (Map.lookup (origin p) withoutPrincipal))
                    ]


-- | 縮小は、それを知らずに引き継いだ登録にも効く。知った後の登録は、改めて権限を与えたものなので効かない。
spreadWithdrawals
    :: Ord permission
    => (Number -> Number -> Bool)
    -> [Admission permission]
    -> Cuts (Principal, permission)
    -> Cuts (Principal, permission)
spreadWithdrawals knew admissions = untilStable \known ->
    Map.fromListWith
        IntSet.union
        [ ((admitted a, permission), unseen)
        | a <- admissions
        , Just old <- [predecessor a]
        , ((p, permission), cut) <- Map.toList known
        , p == old
        , let
            unseen = IntSet.filter (not . knew (admittedIn a)) cut
        , not (IntSet.null unseen)
        ]


{- | 失効は、それを知らずに引き継いだ登録と、信頼を失った主体が登録した主体へ広がる。知った後に引き継いだ登録は、
その失効を受けた主体を、改めて認めたものである。

登録したコミットが、登録した主体の失効のすべての祖先にあれば、登録した主体を理由には広げない。登録の裏書きは見ない。
-}
spreadRevocations
    :: Ord permission
    => (Number -> Number -> Bool)
    -> (Number -> IntSet -> IntSet)
    -> [Admission permission]
    -> Cuts (Principal, permission)
    -> Cuts Principal
    -> Cuts Principal
spreadRevocations knew outside admissions withdrawnFrom = untilStable \known ->
    Map.fromListWith
        IntSet.union
        [ (admitted a, cut)
        | a <- admissions
        , cut <-
            [ unseen
            | Just old <- [predecessor a]
            , Just c <- [Map.lookup old known]
            , let
                unseen = IntSet.filter (not . knew (admittedIn a)) c
            , not (IntSet.null unseen)
            ]
                <> [c | p <- Map.keys (vouchers a), Just c <- [Map.lookup p known], uncovered a c]
                <> [ c
                   | (p, permissions) <- Map.toList (vouchers a)
                   , permission <- Set.toList permissions
                   , Just c <- [Map.lookup (p, permission) withdrawnFrom]
                   , uncovered a c
                   ]
        ]
    where
        uncovered a = not . IntSet.null . outside (admittedIn a)


-- | 加えるだけで減らさないので、必ず止まり、加える順によらず同じ集合になる。
untilStable :: Ord key => (Cuts key -> Cuts key) -> Cuts key -> Cuts key
untilStable more known
    | next == known = known
    | otherwise = untilStable more next
    where
        next = Map.unionWith IntSet.union known (more known)


-- | 引き継ぎをさかのぼった、最初の登録。同じ端末が登録し直しても、別の著者とは数えない。
originOf :: [Admission permission] -> Principal -> Principal
originOf admissions = go
    where
        go p = maybe p go (Map.lookup p old)
        old = Map.fromList [(admitted a, p) | a <- admissions, Just p <- [predecessor a]]


-- | そのコミットを祖先に持つ、信頼できる署名付きのコミットの著者。
data Endorsers = One Principal | Several


byAnother :: Principal -> Endorsers -> Bool
byAnother self = \case
    One p -> p /= self
    Several -> True


together :: Endorsers -> Endorsers -> Endorsers
together (One a) (One b) | a == b = One a
together _ _ = Several


endorsementsOf
    :: Ord permission
    => History permission
    -> Standing permission
    -> (Principal -> Principal)
    -> (Number -> Map Principal (Set permission) -> Bool)
    -> IntMap Endorsers
endorsementsOf history standing origin trusted = foldl' pass IntMap.empty [size history - 1, size history - 2 .. 0]
    where
        pass seen n = case own n <> toList (IntMap.lookup n seen) of
            [] -> seen
            e : es ->
                let
                    all' = foldl' together e es
                in
                    foldl' (\m p -> IntMap.insertWith together p all' m) seen (parentNumbers history n)
        own n =
            [ One (origin (author signed))
            | IntMap.notMember n (refusals standing)
            , Just signed <- [signedBy =<< lineageAt history n]
            , trusted n (reliance signed)
            ]
