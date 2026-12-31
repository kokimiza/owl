{- | 採否と状態（設計書 3 章）。

一つのコミットの採否は、その祖先と、失効・縮小の境界だけで決まる。並行するコミットと、届いた順は入らない。並行する二つが
合わないことは、どちらかの採否ではなく、先端の組の性質として 'Reading' で返す。
-}
module Eyrie.Judge
    ( Rules (..)
    , Evaluation
    , evaluate
    , Change (..)
    , Progress (..)
    , advance
    , history
    , reading
    , judgementOf
    , judgements
    , adoptedHeads
    , setAside
    , authorityOf
    , contested
    , safeKeys
    , currentKeys
    , isServed
    , spare
    , overflow
    , sparedFrom
    , attributed
    )
where

import Control.Monad (foldM)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.State.Strict (gets, modify', runStateT)
import Data.Foldable (for_, toList)
import Data.IntMap.Strict (IntMap)
import Data.IntSet (IntSet)
import Data.List.NonEmpty (NonEmpty (..), nonEmpty)
import Data.Map.Strict (Map)
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Set (Set)
import GHC.Conc (par)

import Data.IntMap.Strict qualified as IntMap
import Data.IntSet qualified as IntSet
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Eyrie.Commit
import Eyrie.History
import Eyrie.Judge.Authority
import Eyrie.Judge.Boundary
import Eyrie.Judge.Join
import Eyrie.Judge.Judgement
import Eyrie.Judge.Keys
import Eyrie.Judge.Spare
import Eyrie.Judge.States


-- | 利用側が渡す判断。支配イベントの可否は、状態を見ずに決める（FR-EYR-113）。
data Rules permission commit state violation = Rules {
    powers :: Powers permission
    , chosen :: Map Principal CommitId
    {- ^ 一度だけ使える主体の使用のうち、人が選んだもの。ほかの使用は、届いた順によらず断る（FR-EYR-132）。
    履歴の中には書けない。盗んだ者にも書けるからである。変えたら、'evaluate' からやり直す
    -}
    , rule :: Rule permission commit state violation
    }


data Evaluation permission state violation = Evaluation {
    history :: !(History permission)
    , standing :: !(Standing permission)
    , limits :: !(Limits permission)
    , known :: !(Verdicts permission violation)
    , states :: !(IntMap state)
    , heads :: !IntSet
    , reading :: !(Reading state violation)
    -- ^ 採用された先端を合わせた結果
    , apart :: !(Verdicts permission violation)
    -- ^ 境界を見ずに、祖先だけから決めた採否。一度決まれば変わらない
    , apartStates :: !(IntMap state)
    }


-- | 採否が変わったコミットの、前と後（FR-EYR-055）。
data Change permission violation = Change {
    was :: !(Judgement permission violation)
    , became :: !(Judgement permission violation)
    }
    deriving stock (Eq, Show)


data Progress permission state violation = Progress {
    evaluation :: Evaluation permission state violation
    , refusedEntry :: Map CommitId Defect
    -- ^ 履歴に入れなかったもの。親が届いていないだけなら、届いてから渡し直す
    , changes :: Map CommitId (Change permission violation)
    }


-- | 根だけの記録から始める。イベントは、渡された関数で一つずつ読む。
evaluate
    :: (Monad m, Ord permission)
    => Rules permission commit state violation
    -> (CommitId -> m commit)
    -> Footprint permission
    -> m (Either Defect (Evaluation permission state violation))
evaluate rules fetching root = traverse from (begin root)
    where
        from h = fst <$> judgeFrom rules fetching (h, blank h)
        blank h =
            Evaluation
                h
                noStanding
                noLimits
                noVerdicts
                IntMap.empty
                IntSet.empty
                (Agreed Set.empty (start (rule rules)))
                noVerdicts
                IntMap.empty


-- | まとめて加え、採否を一度だけ計算し直す（FR-EYR-113）。親は子より先に並べる。
advance
    :: (Eq violation, Monad m, Ord permission)
    => Rules permission commit state violation
    -> (CommitId -> m commit)
    -> [Footprint permission]
    -> Evaluation permission state violation
    -> m (Progress permission state violation)
advance rules fetching footprints old = do
    (new, stale) <- judgeFrom rules fetching (larger, old)
    pure
        (Progress new refused (changedBetween larger stale (verdicts (known old)) (verdicts (known new))))
    where
        (larger, refused) = fitting footprints (history old)


judgementOf
    :: Evaluation permission state violation -> CommitId -> Maybe (Judgement permission violation)
judgementOf e i = numberOf (history e) i >>= \n -> IntMap.lookup n (verdicts (known e))


judgements :: Evaluation permission state violation -> Map CommitId (Judgement permission violation)
judgements e =
    Map.fromList [(i, j) | (n, j) <- IntMap.toList (verdicts (known e)), Just i <- [idOf (history e) n]]


-- | 採用されたコミットのうち、採用された子孫を持たないもの。追記と統合の親になる（FR-EYR-103）。
adoptedHeads :: Evaluation permission state violation -> Set CommitId
adoptedHeads e = idsOf (history e) (heads e)


-- | いまの先端で、解決によって外されているコミット。
setAside :: Evaluation permission state violation -> Set CommitId
setAside e = idsOf (history e) (snd (droppedBy (history e) IntSet.empty resolutions))
    where
        resolutions =
            IntSet.unions [r | n <- IntSet.toList (heads e), Just r <- [IntMap.lookup n (resolved (known e))]]


-- | そのコミットの後の、権限の状態。採用されていないコミットが登録した主体は、有効とは答えない（FR-EYR-144）。
authorityOf
    :: Ord permission => Evaluation permission state violation -> CommitId -> Maybe (Authority permission)
authorityOf e =
    fmap (foundedOn (isSoundIn (history e) (standing e) (known e)) . authorityAt (standing e))
        . numberOf (history e)


-- | 一度だけ使える主体のうち、並行して二度以上使われたものと、その使用。どれを残すかは人が決め、'chosen' に渡す。
contested :: Evaluation permission state violation -> Map Principal (Set CommitId)
contested e = idsOf (history e) <$> rivalUses (standing e)


{- | その主体が、そのコミットを書くのに使ってよい鍵（FR-EYR-131）。書こうとするコミットを加えた評価で尋ねる。空なら、
書かずに断り、新しい鍵を渡すコミットを先に書く。
-}
safeKeys
    :: Ord permission => Principal -> CommitId -> Evaluation permission state violation -> Set KeyName
safeKeys writer i e = Map.keysSet (safeHandings writer i e)


{- | 'safeKeys' のうち、新しい鍵に置き換わっていないもの。書くときは、この中から選ぶ。鍵を替えるのは、古い鍵が漏れたかもしれない
ときでもある。失効した者がいなくても、替えた後に古い鍵では書かない。
-}
currentKeys
    :: Ord permission => Principal -> CommitId -> Evaluation permission state violation -> Set KeyName
currentKeys writer i e = newestOf (history e) (safeHandings writer i e)


safeHandings
    :: Ord permission
    => Principal -> CommitId -> Evaluation permission state violation -> Map KeyName IntSet
safeHandings writer i e =
    foldMap
        ( safeKeysAt
            (history e)
            (standing e)
            (limits e)
            (isAdoptedIn (history e) (known e))
            (isSoundIn (history e) (standing e) (known e))
            writer
        )
        (numberOf (history e) i)


{- | いま、この主体に記録を渡してよいか。どの分岐の失効も効く。登録が採用されていないものと、使い切ったものと、信頼を失った
主体が登録したものにも渡さない。
-}
isServed :: Ord permission => Evaluation permission state violation -> Principal -> Bool
isServed e p =
    any (Map.member p . everyEnrolment . authorityAt (standing e)) (numberOf (history e) (enrolledIn p))
        && isSoundIn (history e) (standing e) (known e) p
        && Map.notMember p (distrusted (limits e))
        && Map.notMember p (uses (standing e))


-- | 捨てても、残りの答えが変わらないコミット。失効した端末が書き続けたものなど（FR-EYR-123）。
spare :: Ord permission => Evaluation permission state violation -> Set CommitId
spare e = idsOf (history e) (spareNumbers e)


spareNumbers :: Ord permission => Evaluation permission state violation -> IntSet
spareNumbers e = spareAmong (history e) (limits e) (verdicts (known e))


-- | 捨てられるもののうち、合わせた大きさが上限を超える分。
overflow
    :: Ord permission => (CommitId -> Int) -> Int -> Evaluation permission state violation -> Set CommitId
overflow sizeOf allowance e =
    idsOf
        (history e)
        (overflowing (history e) (maybe 0 sizeOf . idOf (history e)) allowance (spareNumbers e))


-- | 捨てられるもののうち、これらの主体が書いたものと、その子孫。相手がもう受け取らないもの（設計書 5.8）。
sparedFrom
    :: Ord permission => Set Principal -> Evaluation permission state violation -> Set CommitId
sparedFrom who e = idsOf (history e) (spareBy (history e) who (spareNumbers e))


-- | 書いた主体。統合なら、その元になったコミットの著者。
attributed :: Evaluation permission state violation -> CommitId -> Maybe Principal
attributed e i = numberOf (history e) i >>= writerOf (history e)


idsOf :: History permission -> IntSet -> Set CommitId
idsOf h = Set.fromList . foldMap (toList . idOf h) . IntSet.toList


{- | 前の結果から、大きくなった履歴の採否を計算する。計算し直したコミットも返す。

初めに、境界を見ずに、祖先だけから新しいコミットの採否を決める（@apart@）。ここで断られたコミットの登録は、第 1 層で無いものに
する。祖先だけで決まるので、後から届いた失効や縮小では変わらない。変わると、失効を受ける者が、失効させた者の登録を断らせて、
失効を消せる（FR-EYR-146）。

次に、境界の外のコミットを除いて決め直す。計算し直すものが境界の外にも、その先にもなければ、初めの採否がそのまま答えになる。
-}
judgeFrom
    :: (Monad m, Ord permission)
    => Rules permission commit state violation
    -> (CommitId -> m commit)
    -> (History permission, Evaluation permission state violation)
    -> m (Evaluation permission state violation, IntSet)
judgeFrom rules fetching (h, old) = do
    ((standing', apart'), apartReached) <-
        runStateT
            (admitting (standing old, apart old) fresh)
            (IntMap.union (apartStates old) (IntMap.withoutKeys (states old) (downstream (limits old))))
    let
        (limits', moved) = extendLimits h standing' judged (limits old)
        stale = staleSince h judged moved
        from = sourceWith standing'
        remembered = without stale (known old)
        rejudge =
            foldM
                (settle from (boundary limits') (youngestOf (IntSet.toAscList stale)))
                remembered
                (IntSet.toAscList stale)
        kept' = IntMap.withoutKeys (states old) stale
    (now, reached) <-
        if IntSet.disjoint stale (downstream limits')
            then
                pure
                    (remembered `with` only stale apart', IntMap.union kept' (IntMap.restrictKeys apartReached stale))
            else runStateT rejudge kept'
    let
        tops = topmost h judged stale (heads old) (verdicts now)
    (answer, final) <- runStateT (readHeads from now tops) reached
    pure
        ( Evaluation
            h
            standing'
            limits'
            now
            (IntMap.restrictKeys final (IntSet.union tops kept))
            tops
            answer
            apart'
            (IntMap.restrictKeys apartReached kept)
        , stale
        )
    where
        judged = nextAfter (verdicts (known old))
        fresh = [judged .. size h - 1]
        kept = worthKeeping h
        sourceWith standing' = Source (rule rules) fetching h (rivalUses standing') standing'
        youngestOf ns = IntMap.fromList [(p, n) | n <- ns, p <- parentNumbers h n]
        youngestFresh = youngestOf fresh
        without gone (Verdicts v r) = Verdicts (IntMap.withoutKeys v gone) (IntMap.withoutKeys r gone)
        only some (Verdicts v r) = Verdicts (IntMap.restrictKeys v some) (IntMap.restrictKeys r some)
        with (Verdicts v r) (Verdicts v' r') = Verdicts (IntMap.union v v') (IntMap.union r r')

        -- 支配イベントのない一本道では、先行する記録の採否で登録も権限も変わらない。
        -- 境界を当て直す段階・統合・解決・分岐をまたいで予測しない。
        admitting initial ns = case rule rules of
            Rule {} -> foldM admit initial ns
            Predictable _ check forecast -> go initial ns
                where
                    go pair [] = pure pair
                    go pair@(standing', now) allNs@(n : rest) = do
                        let
                            one = admit pair n >>= (\next -> go next rest)
                        case parentNumbers h n of
                            [parent] | not (null rest) -> do
                                prior <- gets (IntMap.lookup parent)
                                case (prior, consecutive now standing' parent (take 16 allNs)) of
                                    (Just before, group@(_ : _ : _)) -> do
                                        inputs <- traverse (\(k, at, _) -> (k,at,) <$> lift (fetching (self at))) group
                                        next <- foldM (save youngestFresh) now (checked before inputs)
                                        let
                                            finalStanding = foldl' (\_ (_, _, larger) -> larger) standing' group
                                        go (finalStanding, next) (drop (length group) allNs)
                                    _ -> one
                            _ -> one

                    consecutive now standing' parent (n : rest)
                        | Just (Events _ signed controls) <- lineageAt h n
                        , Map.null controls
                        , parentNumbers h n == [parent]
                        , Just i <- idOf h n
                        , let
                            larger = extendStanding (powers rules) (chosen rules) h standing' n
                        , IntMap.notMember n (refusals larger)
                        , all (isSoundIn h larger now) (Map.keys (reliance signed))
                        , let
                            at = standpointOf (sourceWith larger) now n i =
                            (n, at, larger) : consecutive now larger n rest
                    consecutive _ _ _ _ = []

                    -- 予測は次の検証の入力にだけ使う。拒否以後の先行計算は捨て、実際の状態からやり直す。
                    checked before inputs =
                        let
                            planned = plan before inputs
                        in
                            foldr (\(_, result) -> par result) (commitResults before inputs planned) planned
                    plan _ [] = []
                    plan before ((n, at, body) : rest) =
                        (n, check at body before) : case rest of
                            [] -> []
                            _ -> maybe [] (\after -> plan after rest) (forecast at body before)
                    commitResults before (_ : rest) ((n, result) : more) = case result of
                        Right after -> (n, (Adopted, Just after)) : commitResults after rest more
                        Left problem -> (n, (Violates problem, Just before)) : serial before rest
                    commitResults before rest _ = serial before rest
                    serial _ [] = []
                    serial before ((n, at, body) : rest) = case check at body before of
                        Left problem -> (n, (Violates problem, Just before)) : serial before rest
                        Right after -> (n, (Adopted, Just after)) : serial after rest

        admit (standing', now) n = do
            let
                larger = extendStanding (powers rules) (chosen rules) h standing' n
            next <- settle (sourceWith larger) IntMap.empty youngestFresh now n
            pure (if any isTurnedDown (IntMap.lookup n (verdicts next)) then mute h n larger else larger, next)
        isTurnedDown = \case
            Adopted -> False
            -- 支配イベントは、もともと一つも効かない
            Unauthorised _ -> False
            _ -> True

        settle from boundary' youngest now n = do
            result <- judgeCommit from (standings from) boundary' now n
            save youngest now (n, result)

        save youngest now (n, (verdict, state)) = do
            for_ state (modify' . IntMap.insert n)
            -- 子をすべて見終えた親の状態は手放す
            for_ (parentNumbers h n) \p ->
                if IntMap.lookup p youngest == Just n && IntSet.notMember p kept
                    then modify' (IntMap.delete p)
                    else pure ()
            let
                inherited = foldMap (\p -> IntMap.findWithDefault IntSet.empty p (resolved now)) (parentNumbers h n)
                own = case lineageAt h n of
                    Just (Resolution {}) | isAdopted verdict -> IntSet.insert n inherited
                    _ -> inherited
            pure (Verdicts (IntMap.insert n verdict (verdicts now)) (IntMap.insert n own (resolved now)))


-- | 計算し直すもの。新しいコミットと、境界の結果が変わったコミットと、それらの子孫だけ（設計書 3.10）。
staleSince :: History permission -> Int -> IntSet -> IntSet
staleSince h judged moved = foldl' spread IntSet.empty [first .. size h - 1]
    where
        first = maybe judged (min judged . fst) (IntSet.minView moved)
        spread found n
            | n >= judged || IntSet.member n moved || any (`IntSet.member` found) (parentNumbers h n) =
                IntSet.insert n found
            | otherwise = found


{- | 一つのコミットの採否と、その後の状態。除外されたコミットの状態は、親の状態と同じ。統合と解決には、代わりになる状態が
ないので、除外されれば、その先の計算は途切れる。
-}
judgeCommit
    :: (Monad m, Ord permission)
    => Source permission commit state violation m
    -> Standing permission
    -> Boundary
    -> Verdicts permission violation
    -> Number
    -> Reached state m (Judgement permission violation, Maybe state)
judgeCommit from standing' boundary' now n = case (,) <$> idOf h n <*> lineageAt h n of
    Nothing -> pure (Adopted, Nothing)
    Just (self, commit) -> case commit of
        Root _ _ -> stepped self (start (sourceRule from))
        Events {} -> do
            before <- maybe (pure Nothing) (stateAt from now) (listToMaybe parents)
            case (excluded, before) of
                (Just verdict, _) -> pure (verdict, before)
                (Nothing, Nothing) -> pure (Groundless (parentOr self), Nothing)
                (Nothing, Just s) -> maybe (stepped self s) (\verdict -> pure (verdict, Just s)) (unfounded commit)
        Merge _ -> maybe (joined self IntSet.empty) (\verdict -> pure (verdict, Nothing)) excluded
        Resolution _ drops _
            | Just verdict <- excluded -> pure (verdict, Nothing)
            | Just verdict <- unfounded commit -> pure (verdict, Nothing)
            | wrong <- misplacedDrops h n drops, not (Set.null wrong) -> pure (MisplacedDrops wrong, Nothing)
            | otherwise -> joined self (dropsAt h n)
    where
        h = source from
        parents = parentNumbers h n
        parentOr self = maybe self (\p -> maybe self id (idOf h p)) (listToMaybe parents)
        excluded = case (IntMap.lookup n (refusals standing'), IntMap.lookup n boundary') of
            (Just reasons, _) ->
                Just (maybe (Unauthorised reasons) Unfounded (nonEmpty [p | EnrolledByRefused p <- toList reasons]))
            (Nothing, Just causes) -> Just (BeyondBoundary causes)
            (Nothing, Nothing) -> Nothing
        -- 規則が断った記録でも、登録は第1層で効いている。登録した記録は祖先なので、採否はもう決まっている
        unfounded commit =
            Unfounded
                <$> nonEmpty
                    [ p
                    | p <- (Map.keys . reliance =<< toList (signedBy commit)) <> empowered
                    , not (isSoundIn h standing' now p)
                    ]
            where
                -- 引き継ぎと、鍵の渡し先。失効と縮小は、採用されていない登録も対象にできる
                empowered =
                    Map.elems (controlsOf commit) >>= \case
                        Enrol enrolment -> toList (succeeds enrolment)
                        Entrust _ recipients -> [p | Enrolled p <- Set.toList recipients]
                        _ -> []
        stepped self s = do
            commit <- lift (fetch from self)
            let
                !at = standpointOf from now n self
            pure
                ( either
                    (\v -> (Violates v, Just s))
                    (\s' -> (Adopted, Just s'))
                    (step (sourceRule from) at commit s)
                )
        joined self extra
            | bad : _ <-
                [q | p <- parents, not (any isAdopted (IntMap.lookup p (verdicts now))), Just q <- [idOf h p]] =
                pure (Groundless bad, Nothing)
            | otherwise =
                maybe
                    (pure (Groundless self, Nothing))
                    (fmap (either (\c -> (DoesNotJoin c, Nothing)) (\s -> (Adopted, Just s))) . joinedAt from now extra)
                    (nonEmpty parents)


{- | 採用されたコミットのうち、採用された子孫を持たないもの。新しいコミットのほかが変わっていなければ、前の先端から、
新しいものの祖先を除くだけで済む。
-}
topmost
    :: History permission
    -> Int
    -> IntSet
    -> IntSet
    -> IntMap (Judgement permission violation)
    -> IntSet
topmost h judged stale before vs
    | any ((< judged) . fst) (IntSet.minView stale) = fst (among [size h - 1, size h - 2 .. 0])
    | otherwise =
        IntSet.union fresh (passing IntSet.empty before (IntSet.toList (fst (IntSet.split judged above))))
    where
        (fresh, above) = among (IntSet.toDescList stale)
        -- 採用されたものに着いたら止まる。前の先端でなければ、その祖先にも先端はない
        passing seen left = \case
            [] -> left
            n : rest
                | IntSet.member n seen -> passing seen left rest
                | any isAdopted (IntMap.lookup n vs) -> passing (IntSet.insert n seen) (IntSet.delete n left) rest
                | otherwise -> passing (IntSet.insert n seen) left (parentNumbers h n <> rest)
        among = foldl' visit (IntSet.empty, IntSet.empty)
        visit (tops, covered) n
            | IntSet.member n covered = (tops, over)
            | any isAdopted (IntMap.lookup n vs) = (IntSet.insert n tops, over)
            | otherwise = (tops, covered)
            where
                over = IntSet.union covered (IntSet.fromList (parentNumbers h n))


-- | 途中の状態を持ち続けるコミット。末尾から間を空けて選んだものと、新しい分岐の根元。
worthKeeping :: History permission -> IntSet
worthKeeping h = IntSet.fromList (filter (>= 0) (map (size h -) [1, 2, 17, 257, 4097]) <> take 64 forks)
    where
        forks = takeWhile (>= size h - 4096) (IntSet.toDescList (branched h))


readHeads
    :: (Monad m, Ord permission)
    => Source permission commit state violation m
    -> Verdicts permission violation
    -> IntSet
    -> Reached state m (Reading state violation)
readHeads from now tops = case nonEmpty (IntSet.toList tops) of
    Nothing -> pure (Agreed Set.empty initial)
    -- 一つなら、合わせるものがない
    Just (n :| []) -> Agreed (idsOf h tops) . fromMaybe initial <$> stateAt from now n
    Just ns ->
        joined ns >>= \case
            Right s -> pure (Agreed (idsOf h tops) s)
            Left c -> do
                -- 番号は端末ごとに違うので、識別子の順に並べる
                let
                    named = Map.toAscList (Map.fromList [(i, n) | n <- toList ns, Just i <- [idOf h n]])
                pairs <- traverse clashOf [(a, b) | a <- named, b <- named, fst a < fst b]
                own <- traverse (\(i, n) -> (i,) <$> stateAt from now n) named
                pure
                    ( Conflicted
                        Conflict {
                            clash = c
                            , clashing = concat pairs
                            , branches = Map.fromList [(i, s) | (i, Just s) <- own]
                            , parted = divergence h (toList ns)
                            }
                    )
    where
        h = source from
        initial = start (sourceRule from)
        joined = joinedAt from now IntSet.empty
        clashOf ((i, a), (j, b)) =
            joined (a :| [b]) >>= \result -> pure [(i, j, c) | Left c <- [result]]


changedBetween
    :: (Eq permission, Eq violation)
    => History permission
    -> IntSet
    -> IntMap (Judgement permission violation)
    -> IntMap (Judgement permission violation)
    -> Map CommitId (Change permission violation)
changedBetween h stale before after =
    Map.fromList
        [ (i, Change a b)
        | (n, a) <- IntMap.toList (IntMap.restrictKeys before stale)
        , Just b <- [IntMap.lookup n after]
        , a /= b
        , Just i <- [idOf h n]
        ]
