{- | 第 2 層：境界（設計書 3.5）。

失効・縮小された主体のコミットは、その失効・縮小の__すべて__の祖先にあるか、別の著者が裏書きしたときだけ受け入れる。
見るのは、履歴の形と第 1 層の結果だけである。
-}
module Eyrie.Judge.Boundary
    ( Boundary
    , Limits (..)
    , noLimits
    , extendLimits
    )
where

import Control.Monad (foldM)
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


data Limits permission = Limits {
    boundary :: !Boundary
    , distrusted :: !(Cuts Principal)
    -- ^ 信頼を失った主体。失効したものをすべて含む
    , narrowed :: !(Cuts (Principal, permission))
    -- ^ 取り上げられた権限
    , downstream :: !IntSet
    -- ^ 境界の外のコミットと、その子孫
    }


noLimits :: Limits permission
noLimits = Limits IntMap.empty Map.empty Map.empty IntSet.empty


{- | 大きくなった履歴の境界と、結果が変わった古いコミット。渡す番号から後が、新しいもの。

新しいコミットが古いものの結果を変えるのは、登録・失効・縮小を含むときと、境界の外のコミットを裏書きするときだけである。
どちらでもなければ、新しいものだけを見る。結果は、初めから計算したものと同じになる。
-}
extendLimits
    :: Ord permission
    => History permission
    -> Standing permission
    -> Number
    -> Limits permission
    -> (Limits permission, IntSet)
extendLimits history standing from old = maybe (whole, moved) (,IntSet.empty) quick
    where
        fresh = [from .. size history - 1]
        quick
            | any (any shifts) (snd (IntMap.split (from - 1) (effectiveControls standing))) = Nothing
            | otherwise = foldM alone old fresh
        shifts = \case
            Entrust _ _ -> False
            _ -> True
        alone limits n
            | any (`IntSet.member` downstream limits) (parentNumbers history n) = Nothing
            | otherwise = Just (maybe limits (turnedAway limits n) (nonEmpty (Set.toList (causes limits n))))
        turnedAway limits n some =
            limits {
                boundary = IntMap.insert n some (boundary limits)
                , downstream = IntSet.insert n (downstream limits)
                }
        -- 新しいものは、どの失効・縮小の祖先でもなく、まだだれも裏書きしていない
        causes limits n =
            foldMap
                (\(p, permissions) -> idsIn history (foldMap id (cutsOn limits p permissions)))
                (Map.toList (foldMap reliance (signedBy =<< lineageAt history n)))
        cutsOn limits p permissions =
            toList (Map.lookup p (distrusted limits))
                <> [c | x <- Set.toList permissions, Just c <- [Map.lookup (p, x) (narrowed limits)]]

        whole = judgeBoundary history standing
        moved =
            IntMap.keysSet
                ( IntMap.mergeWithKey
                    (\_ a b -> if a == b then Nothing else Just ())
                    (() <$)
                    (() <$)
                    (boundary old)
                    (boundary whole)
                )


idsIn :: History permission -> IntSet -> Set CommitId
idsIn history = Set.fromList . foldMap (toList . idOf history) . IntSet.toList


judgeBoundary :: Ord permission => History permission -> Standing permission -> Limits permission
judgeBoundary history standing
    | null revocations && null withdrawals = noLimits
    | otherwise =
        Limits outsiders distrusted withdrawnFrom (foldl' below IntSet.empty [0 .. size history - 1])
    where
        outsiders = foldl' settle IntMap.empty [0 .. size history - 1]
        below found n
            | IntMap.member n outsiders || any (`IntSet.member` found) (parentNumbers history n) =
                IntSet.insert n found
            | otherwise = found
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
        -- 互いに取り上げ合うコミットは、どちらも境界の内側に置く（MB7）。
        -- 片方だけ外に置くと、届いた順で効く方が決まり、端末ごとに構成員が食い違う。
        -- 取り上げるだけのコミットに限る。裏書きには数えない（entitled は別に見る）。
        mutualTaking n signed m =
            takingOnly n
                && m /= n
                && takingOnly m
                && author signed `Set.notMember` muted standing
                && case signedBy =<< lineageAt history m of
                    Nothing -> False
                    Just other ->
                        origin (author other) /= origin (author signed)
                            && author other `Set.notMember` muted standing
                            && enrolledBeforeBoth (author signed) n m
                            && enrolledBeforeBoth (author other) n m
                            && origin (author signed) `elem` targetsOf m
                            && origin (author other) `elem` targetsOf n
                            && not (isWithin history m n)
                            && not (isWithin history n m)
        -- 両方の著者が、並行する前から登録されていたときだけ互いとみなす。
        -- 片方の系列で登録された主体が、もう片方を取り上げても、互いではない
        enrolledBeforeBoth principal n m = case numberOf history (enrolledIn principal) of
            Nothing -> False
            Just enrolled -> isWithin history enrolled n && isWithin history enrolled m
        takingOnly n = case IntMap.lookup n (effectiveControls standing) of
            Nothing -> False
            Just cs ->
                not (Map.null cs)
                    && all onlyTaking (Map.elems cs)
                    && any taking (Map.elems cs)
        targetsOf n =
            [ origin target
            | cs <- toList (IntMap.lookup n (effectiveControls standing))
            , control <- Map.elems cs
            , target <- case control of
                Revoke target -> [target]
                Withdraw target _ -> [target]
                _ -> []
            ]
        onlyTaking = \case
            Revoke _ -> True
            Withdraw _ _ -> True
            Entrust _ _ -> True
            _ -> False
        taking = \case
            Revoke _ -> True
            Withdraw _ _ -> True
            _ -> False
        -- 失効が知っているコミットは境界の内側なので、その主体が後で止められても、裏書きに数え続ける
        trusted n = all (all (IntSet.null . outside n) . (`Map.lookup` distrusted)) . Map.keys
        relianceAt n = foldMap reliance (signedBy =<< lineageAt history n)
        -- 取り上げられた権限を、取り上げた者の知らないところで使った記録も、裏書きに数えない
        entitled n relied =
            trusted n relied
                && all (IntSet.null . uncurry (withdrawnOutside n)) (Map.toList relied)
        withdrawnOutside n p permissions =
            outside
                n
                (IntSet.unions [c | x <- Set.toList permissions, Just c <- [Map.lookup (p, x) withdrawnFrom]])
        records = wordsOf ForRecords
        enrolments = wordsOf ForEnrolments
        wordsOf weight = Words (endorsementsOf history standing weight origin entitled) (withoutPrincipal weight)
        -- 権限を減らされた主体は信頼を失わないので、その主体に頼るコミットを裏書きから除いて数え直す
        withoutPrincipal weight =
            Map.fromSet
                ( \o ->
                    endorsementsOf
                        history
                        standing
                        weight
                        origin
                        (\n relied -> entitled n relied && all ((/= o) . origin) (Map.keys relied))
                )
                (Set.map (origin . fst) (Map.keysSet withdrawnFrom))

        settle found n = case lineageAt history n of
            Nothing -> found
            Just commit
                | Just signed <- signedBy commit -> record (causesOf found n signed)
                | otherwise ->
                    record
                        ( Set.unions
                            [ Set.fromList (toList causes) | p <- parentNumbers history n, Just causes <- [IntMap.lookup p found]
                            ]
                        )
            where
                record causes = maybe found (\some -> IntMap.insert n some found) (nonEmpty (Set.toList causes))

        causesOf found n signed
            | all (`IntMap.notMember` found) (parentNumbers history n) =
                Set.filter (not . reciprocated) causes
            | otherwise = causes
            where
                -- 別の端末や復旧鍵からの失効は、相互の取り上げと並行していても効く。
                causes = Set.unions (revokedCauses : withdrawnCauses)
                reciprocated cause = maybe False (mutualTaking n signed) (numberOf history cause)
                self = origin (author signed)
                heard = if IntSet.member n (weighty standing) then enrolments else records
                ids = idsIn history
                endorsedIn = any (byAnother self) . IntMap.lookup n
                revokedCauses
                    | endorsedIn (anyone heard) = Set.empty
                    | otherwise =
                        foldMap (\p -> ids (foldMap (outside n) (Map.lookup p distrusted))) (Map.keys (relianceAt n))
                withdrawnCauses =
                    [ ids missing
                    | (p, permissions) <- Map.toList (relianceAt n)
                    , let
                        missing = withdrawnOutside n p permissions
                    , not (IntSet.null missing)
                    , not (any endorsedIn (Map.lookup (origin p) (others heard)))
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


-- | コミットごとの、数えてよい重さの裏書きをした著者。
data Words = Words {
    anyone :: IntMap Endorsers
    , others :: Map Principal (IntMap Endorsers)
    -- ^ その主体に頼る記録を除いたもの
    }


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
    -> Endorsing
    -> (Principal -> Principal)
    -> (Number -> Map Principal (Set permission) -> Bool)
    -> IntMap Endorsers
endorsementsOf history standing weight origin counts = foldl' pass IntMap.empty [size history - 1, size history - 2 .. 0]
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
            | any (>= weight) (IntMap.lookup n (given standing))
            , Just signed <- [signedBy =<< lineageAt history n]
            , counts n (reliance signed)
            ]
