{- | 採否の定義を、速さを考えずにそのまま書いたもの。実装と答えを比べるために使う。

集合と「すべて」「ある」だけで書き、番号・走査の順・途中の状態の使い回しを持ち込まない。
-}
module Definition (Verdict (..), Outcome (..), verdictOf, define) where

import Control.Monad (foldM)
import Data.Map.Strict (Map)
import Data.Maybe (isJust, listToMaybe, mapMaybe)
import Data.Set (Set)

import Data.Map.Lazy qualified as Map
import Data.Set qualified as Set

import Eyrie hiding (ancestorsOf)
import Eyrie.Testing.Bank
import Eyrie.Testing.Scenario


data Verdict = In | Refused | Beyond | Wrong Problem | Unjoined | BadDrops | NoGround | Rootless
    deriving stock (Eq, Show)


data Outcome = Outcome {
    outcomes :: Map CommitId Verdict
    , tops :: Set CommitId
    , whole :: Maybe Balances
    -- ^ 合わせた状態。合わなければない
    , fitting :: Principal -> CommitId -> Set KeyName
    -- ^ その主体が、そのコミットを書くのに使ってよい鍵
    }


verdictOf :: Judgement Permission Problem -> Verdict
verdictOf = \case
    Adopted -> In
    Unauthorised _ -> Refused
    BeyondBoundary _ -> Beyond
    Violates v -> Wrong v
    DoesNotJoin _ -> Unjoined
    MisplacedDrops _ -> BadDrops
    Groundless _ -> NoGround
    Unfounded _ -> Rootless


{- | 規則が断ったコミットの登録は、無いものとする。断ったかは、失効の境界を見ずに、祖先だけから決める。祖先の登録が決まれば
子孫も決まるので、変わらなくなるまで求め直せば、一つに決まる。
-}
define :: Map Principal CommitId -> Scenario -> Outcome
define choice s = fst (defineWithout True (settling Set.empty) choice s)
    where
        settling muted'
            | down == muted' = muted'
            | otherwise = settling down
            where
                down = snd (defineWithout False muted' choice s)


-- | 初めの引数は、境界を見るか。二つ目の答えは、規則が断ったコミットが登録した主体。
defineWithout
    :: Bool -> Set Principal -> Map Principal CommitId -> Scenario -> (Outcome, Set Principal)
defineWithout bounded muted' choice s =
    ( Outcome judged heads (either (const Nothing) Just (joined heads Set.empty)) fit
    , Set.fromList [p | (i, p, _) <- enrolments, isDown (fst (result i))]
    )
    where
        isDown = \case
            Wrong _ -> True
            Rootless -> True
            NoGround -> True
            _ -> False
        leansOnNothing i =
            or
                [ Set.member p muted' && isJust (enrolment (before i) p)
                | Just signed <- [signedBy (line i)]
                , p <- Map.keys (relied signed)
                ]
        sound p = adopted (enrolledIn p) && Set.notMember p muted'
        origin' = identity (footprint (root s))
        commits = Map.fromList [(identity (footprint w), w) | w <- root s : later s]
        everything = Map.keysSet commits
        line i = maybe (Merge Set.empty) (lineage . footprint) (Map.lookup i commits)
        parents = Set.fromList . parentsOf . line
        up = Map.fromList [(i, Set.insert i (foldMap ancestorsOf (parents i))) | i <- Set.toList everything]
        ancestorsOf i = Map.findWithDefault Set.empty i up
        before i = Set.delete i (ancestorsOf i)

        -- 第 1 層
        lawful = Map.fromSet isLawful everything
        isLawful i = case line i of
            Root _ _ -> True
            Merge _ -> True
            _ | leansOnNothing i -> False
            commit ->
                and
                    [ allowed (before i) p x && Map.lookup p choice `elem` [Nothing, Just i]
                    | Just signed <- [signedBy commit]
                    , (p, xs) <- Map.toList (relied signed)
                    , x <- Nothing : map Just (Set.toList xs)
                    ]
                    && and
                        [ p == author signed || Set.member p (cosigners signed)
                        | Just signed <- [signedBy commit]
                        , (p, xs) <- Map.toList (relied signed)
                        , not (Set.null xs)
                        , Just e <- [enrolment (before i) p]
                        , proof e /= NoProof
                        ]
                    && and
                        [ Set.member (Principal i at) (cosigners signed)
                        | Just signed <- [signedBy commit]
                        , (at, Enrol e) <- Map.toList (controlsOf commit)
                        , proof e == ItsSignatureThroughout
                        ]
                    && and
                        [ allowed (before i) (author signed) (Just Manage) && grantable i (author signed) c
                        | Just signed <- [signedBy commit]
                        , c <- Map.elems (controlsOf commit)
                        ]
                    && and
                        [ Map.keys (relied signed) == [p]
                            && length [() | EnrolForOneUse _ <- Map.elems (controlsOf commit)] == 1
                        | Just signed <- [signedBy commit]
                        , p <- Map.keys (relied signed)
                        , once (before i) p
                        ]
        strength = \case
            NoProof -> 0 :: Int
            ItsSignature -> 1
            ItsSignatureThroughout -> 2
        grantable i who c = granting (before i)
            where
                granting seen = case c of
                    Enrol e ->
                        all (\x -> x == Approve || allowed seen who (Just x)) (grants e)
                            && all
                                ( \p ->
                                    any (\old -> strength (proof old) <= strength (proof e)) (enrolment seen p)
                                        && not (once seen p)
                                )
                                (succeeds e)
                    EnrolForOneUse _ -> once seen who
                    Revoke p -> isJust (enrolment seen p) && not (once seen p)
                    Withdraw p _ -> isJust (enrolment seen p) && not (once seen p)
                    Entrust k to ->
                        all (isRecipient seen) to
                            && (Set.null (holdersIn seen k) || Set.member who (holdersIn seen k))
                isRecipient seen = \case
                    Enrolled p -> isJust (enrolment seen p)
                    EnrolledHere at -> case Map.lookup at (controlsOf (line i)) of
                        Just (Enrol _) -> True
                        Just (EnrolForOneUse _) -> True
                        _ -> False
        once seen p = Set.member p (Set.fromList [Principal i at | (i, at, EnrolForOneUse _) <- effectsIn seen])
        holdersIn seen k =
            Set.fromList
                [ p
                | (i, _, Entrust k' to) <- effectsIn seen
                , k' == k
                , p <- giverOf i <> map (recipient i) (Set.toList to)
                ]
        giverOf i = maybe [] (pure . author) (signedBy (line i))
        recipient i = \case
            Enrolled p -> p
            EnrolledHere at -> Principal i at
        relied signed = Map.insertWith Set.union (author signed) Set.empty (relies signed)
        effects = effectsIn everything
        effectsIn seen =
            [ (i, at, c)
            | i <- Set.toList seen
            , (at, c) <- Map.toList (controlsOf (line i))
            , Map.lookup i lawful == Just True
            ]
        enrolment seen p =
            Map.lookup
                p
                (Map.fromList [(Principal i at, e) | (i, at, c) <- effectsIn seen, Just e <- [enrolling c]])
        enrolling = \case
            Enrol e -> Just e
            EnrolForOneUse ps -> Just (Enrolment ps Nothing ItsSignature)
            _ -> Nothing
        usesIn seen p =
            [ i
            | i <- Set.toList seen
            , i /= origin'
            , Map.lookup i lawful == Just True
            , Just signed <- [signedBy (line i)]
            , Map.member p (relied signed)
            , once (before i) p
            ]
        allowed seen p permission =
            any (\e -> all (`Set.member` grants e) permission) (enrolment seen p)
                && null [() | (_, _, Revoke q) <- effectsIn seen, q == p]
                && null (usesIn seen p)
                && null [() | (_, _, Withdraw q xs) <- effectsIn seen, q == p, Just x <- [permission], Set.member x xs]

        -- 第 2 層
        enrolments = [(i, Principal i at, e) | (i, at, c) <- effects, Just e <- [enrolling c]]
        outside i = Set.filter (\r -> Set.notMember i (ancestorsOf r))
        narrowed = grow
            ( Map.fromListWith
                Set.union
                [((p, x), Set.singleton i) | (i, _, Withdraw p xs) <- effects, x <- Set.toList xs]
            )
            \cuts ->
                [ ((q, x), unknown)
                | (i, q, e) <- enrolments
                , ((p, x), cut) <- Map.toList cuts
                , Just p == succeeds e
                , let
                    unknown = Set.difference cut (ancestorsOf i)
                , not (Set.null unknown)
                ]
        banned = grow (Map.fromListWith Set.union [(p, Set.singleton i) | (i, _, Revoke p) <- effects]) \cuts ->
            [ (q, unknown)
            | (i, q, e) <- enrolments
            , (p, cut) <- Map.toList cuts
            , Just p == succeeds e
            , let
                unknown = Set.difference cut (ancestorsOf i)
            , not (Set.null unknown)
            ]
                <> [ (q, cut)
                   | (i, q, _) <- enrolments
                   , Just signed <- [signedBy (line i)]
                   , (p, xs) <- Map.toList (relied signed)
                   , cut <-
                        mapMaybe (`Map.lookup` cuts) [p] <> [c | x <- Set.toList xs, Just c <- [Map.lookup (p, x) narrowed]]
                   , not (Set.null (outside i cut))
                   ]
        grow
            :: Ord k
            => Map k (Set CommitId) -> (Map k (Set CommitId) -> [(k, Set CommitId)]) -> Map k (Set CommitId)
        grow now more
            | next == now = now
            | otherwise = grow next more
            where
                next = Map.unionWith Set.union now (Map.fromListWith Set.union (more now))
        source p = maybe p source (lookup p [(q, old) | (_, q, e) <- enrolments, Just old <- [succeeds e]])
        vouched who without i =
            or
                [ True
                | v <- Set.toList everything
                , Set.member i (before v)
                , Map.lookup v lawful == Just True
                , Just signed <- [signedBy (line v)]
                , source (author signed) /= source who
                , all (all (Set.null . outside v) . (`Map.lookup` banned)) (Map.keys (relied signed))
                , all (\p -> all ((/= source p) . source) without) (Map.keys (relied signed))
                , and [Set.null (outside v (cutFrom p xs)) | (p, xs) <- Map.toList (relied signed)]
                , any (Set.member Manage) (Map.lookup (author signed) (relied signed))
                    || not (enrolsSomeone i) && allowed (before v) (author signed) (Just Write)
                ]
        cutFrom p xs = Set.unions [c | x <- Set.toList xs, Just c <- [Map.lookup (p, x) narrowed]]
        enrolsSomeone i = or [True | (i', _, _) <- enrolments, i' == i]
        -- 互いに取り上げ合うコミットは、どちらも境界の内側に置く（MB7）
        mutualTaking i cause = case signedBy (line i) of
            Nothing -> False
            Just signed ->
                takingOnly i
                    && Set.notMember (author signed) muted'
                    && or
                        [ source (author other) `elem` targetsOf i
                        | v <- [cause]
                        , v /= i
                        , takingOnly v
                        , Just other <- [signedBy (line v)]
                        , source (author other) /= source (author signed)
                        , Set.notMember (author other) muted'
                        , Set.member (enrolledIn (author signed)) (ancestorsOf i)
                            && Set.member (enrolledIn (author signed)) (ancestorsOf v)
                        , Set.member (enrolledIn (author other)) (ancestorsOf i)
                            && Set.member (enrolledIn (author other)) (ancestorsOf v)
                        , source (author signed) `elem` targetsOf v
                        , Set.notMember v (ancestorsOf i)
                        , Set.notMember i (ancestorsOf v)
                        ]
        takingOnly i =
            let
                cs = [c | (i', _, c) <- effects, i' == i]
            in
                not (null cs) && all onlyTaking cs && any taking cs
        targetsOf i =
            [ source target
            | (i', _, c) <- effects
            , i' == i
            , target <- case c of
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
        -- 互いに取り上げた相手だけを例外にする。第三者による失効は残る。
        excused i cuts = all (\cause -> mutualTaking i cause && all within (parents i)) (outside i cuts)
        within i =
            not bounded || case signedBy (line i) of
                Nothing -> all within (parents i)
                Just signed ->
                    and
                        [ all (excused i) (Map.lookup p banned) || vouched (author signed) Nothing i
                        | p <- Map.keys (relied signed)
                        ]
                        && and
                            [ excused i cut || vouched (author signed) (Just p) i
                            | (p, xs) <- Map.toList (relied signed)
                            , let
                                cut = cutFrom p xs
                            ]

        -- 書くのに使ってよい鍵
        fit writer here = Set.filter isFit (Set.fromList [k | (_, _, Entrust k _) <- effects])
            where
                isFit k =
                    or [adopted i && writer `elem` map fst some | (i, some) <- handings k]
                        && and
                            [ not (Map.member p banned)
                                && sound p
                                && (isGiver || null (usesIn everything p))
                                && all (`Set.member` ancestorsOf here) (disputed p)
                            | (p, isGiver) <- people k
                            ]
                people = concatMap snd . handings
                handings k =
                    [ (i, [(p, True) | p <- giverOf i] <> [(recipient i p, False) | p <- Set.toList to])
                    | (i, _, Entrust k' to) <- effects
                    , k' == k
                    , within i
                    ]
        -- 登録をさかのぼって当たる、競合している使用
        disputed p =
            concat
                [ [i | q <- vouchers, length (usesIn everything q) > 1] <> foldMap disputed vouchers
                | (i, p', _) <- enrolments
                , p' == p
                , i /= origin'
                , let
                    vouchers = maybe [] (Map.keys . relied) (signedBy (line i))
                ]

        -- 第 3 層
        judged = Map.fromSet (fst . result) everything
        results = Map.fromSet judge everything
        result i = Map.findWithDefault (NoGround, Nothing) i results
        adopted i = fst (result i) == In
        judge i = case line i of
            Root _ _ -> apply (start bankRule)
            Events p _ _
                | leansOnNothing i -> (Rootless, snd (result p))
                | Map.lookup i lawful /= Just True -> (Refused, snd (result p))
                | not (within i) -> (Beyond, snd (result p))
                | null (snd (result p)) -> (NoGround, Nothing)
                | not (founded i) -> (Rootless, snd (result p))
                | otherwise -> maybe (NoGround, Nothing) apply (snd (result p))
            Merge ps
                | not (within i) -> (Beyond, Nothing)
                | not (all adopted ps) -> (NoGround, Nothing)
                | otherwise -> either (const (Unjoined, Nothing)) (\st -> (In, Just st)) (joined ps Set.empty)
            Resolution ps drops _
                | leansOnNothing i -> (Rootless, Nothing)
                | Map.lookup i lawful /= Just True -> (Refused, Nothing)
                | not (within i) -> (Beyond, Nothing)
                | not (founded i) -> (Rootless, Nothing)
                | not (wellPlaced i drops) -> (BadDrops, Nothing)
                | not (all adopted ps) -> (NoGround, Nothing)
                | otherwise -> either (const (Unjoined, Nothing)) (\st -> (In, Just st)) (joined ps drops)
            where
                apply st =
                    either
                        (\v -> (Wrong v, Just st))
                        (\st' -> (In, Just st'))
                        (step bankRule (Standpoint i (`Set.member` before i) mempty) (eventsOf i) st)
        -- 頼る主体のすべてが、採用されたコミットで登録されている
        founded i =
            and
                [ sound p
                | Just signed <- [signedBy (line i)]
                , p <- Map.keys (relied signed) <> empowered
                ]
            where
                empowered =
                    Map.elems (controlsOf (line i)) >>= \case
                        Enrol e -> maybe [] pure (succeeds e)
                        Entrust _ to -> [p | Enrolled p <- Set.toList to]
                        _ -> []
        eventsOf i = foldMap events (Map.lookup i commits)
        wellPlaced i drops =
            Set.isSubsetOf drops (before i)
                && and [Set.member c drops | c <- Set.toList (before i), any (`Set.member` drops) (parents c)]

        dropsOf i = case line i of
            Resolution _ drops _ -> drops
            _ -> Set.empty
        isResolution i = case line i of
            Resolution {} -> adopted i
            _ -> False
        -- 効いている解決：効いているほかの解決に外されていないもの
        effective here extra =
            Set.filter
                ( \r -> isResolution r && Set.notMember r extra && not (any (Set.member r . dropsOf) (effectiveAfter r))
                )
                here
            where
                effectiveAfter r = effective (Set.filter (\q -> q /= r && Set.member r (ancestorsOf q)) here) extra
        joined ns extra
            | or [length (usesIn here p) > 1 | (_, p, _) <- enrolments] = Left ()
            | or [restsOn m r | r <- Set.toList live, m <- Set.toList here, adopted m, Set.notMember m gone] =
                Left ()
            | null bases = fold (start bankRule) (ordered here)
            | otherwise = traverse from bases >>= maybe (Left ()) Right . listToMaybe
            where
                here = foldMap ancestorsOf ns
                live = effective here extra
                gone = Set.union extra (foldMap dropsOf live)
                bases =
                    [ b
                    | b <- Set.toAscList ns
                    , Set.intersection gone (ancestorsOf b) == foldMap dropsOf (effective (ancestorsOf b) Set.empty)
                    ]
                from b = maybe (Left ()) (\st -> fold st (ordered (Set.difference here (ancestorsOf b)))) (snd (result b))
                fold = foldM \st i ->
                    if adopted i && Set.notMember i gone && isBusiness i
                        then
                            either
                                (const (Left ()))
                                Right
                                (step bankRule (Standpoint i (`Set.member` before i) mempty) (eventsOf i) st)
                        else Right st
        isBusiness i = case line i of
            Root _ _ -> True
            Events {} -> True
            _ -> False
        -- 解決 r を知らずに、r が外したものを前提にして書かれた。前提は、書いた者から見て外れていなかった祖先
        restsOn m r =
            (isBusiness m || isResolution m)
                && Set.notMember r (ancestorsOf m)
                && Set.notMember m (ancestorsOf r)
                && not (Set.null (Set.intersection (dropsOf r) (premises m)))
        premises m = Set.difference (ancestorsOf m) (foldMap dropsOf (effective (ancestorsOf m) Set.empty))
        -- 並べられるもののうち、いつも最も小さいもの
        ordered set = case [i | i <- Set.toAscList set, Set.null (Set.intersection (parents i) set)] of
            [] -> []
            i : _ -> i : ordered (Set.delete i set)

        heads =
            Set.filter
                (\i -> adopted i && not (any (\c -> adopted c && Set.member i (before c)) (Set.toList everything)))
                everything
