{- | 親について閉じた履歴（設計書 3.2、EI-1・EI-2）。

コミットには、加えた順の番号を付ける。親の番号は必ず子より小さいので、番号の順にたどれば親が先に来る。
番号は手元だけのもので、端末ごとに違う。
-}
module Eyrie.History
    ( History
    , Number
    , Defect (..)
    , begin
    , insert
    , fitting
    , footprintsIn
    , size
    , numberOf
    , idOf
    , lineageAt
    , parentNumbers
    , tips
    , branched
    , nextAfter
    , ancestors
    , beyond
    , isWithin
    , descendants
    , inOrder
    , Divergence (..)
    , divergence
    )
where

import Data.Foldable (toList)
import Data.IntMap.Strict (IntMap)
import Data.IntSet (IntSet)
import Data.List.NonEmpty (NonEmpty, nonEmpty)
import Data.Map.Strict (Map)
import Data.Maybe (fromMaybe)
import Data.Set (Set)

import Data.IntMap.Strict qualified as IntMap
import Data.IntSet qualified as IntSet
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Eyrie.Commit


type Number = Int


data Entry permission = Entry {
    entryId :: !CommitId
    , entryLineage :: !(Lineage permission)
    , entryParents :: ![Number]
    , entryAnnounced :: !(Set Principal)
    -- ^ 自分と祖先が登録した主体。登録が有効かは問わない（署名を確かめる鍵を引くため）
    }


data History permission = History {
    entries :: !(IntMap (Entry permission))
    , numbers :: !(Map CommitId Number)
    , tips :: !IntSet
    -- ^ 子を持たないもの。採否によらない
    , branched :: !IntSet
    -- ^ 子を二つ以上持つもの
    , unchained :: !IntSet
    -- ^ 一つ前の番号だけを親に持つ、とは言えないもの。その間は一本道なので、祖先かどうかを、たどらずに答えられる
    }


data Defect
    = -- | 親が届いていない。届けば検査し直せる
      MissingParents (NonEmpty CommitId)
    | -- | 根でないものから始めた、または二つ目の根
      MisplacedRoot
    | -- | 統合と解決の親が二つに満たない
      TooFewParents
    | -- | 親どうしに親子関係がある
      RelatedParents
    | -- | 署名した主体の登録が祖先にない
      UnknownSigner
    | -- | 根が、登録するときにも署名の要る主体を登録している（FR-EYR-143）。根に署名できるのは著者だけである。イベントの番号
      UnshownInRoot Int
    deriving stock (Eq, Show)


-- | 根から始める。根の著者は、根の中で登録する。
begin :: Footprint permission -> Either Defect (History permission)
begin footprint = case lineage footprint of
    Root signed controls
        | at : _ <-
            [ at
            | (at, Enrol e) <- Map.toList controls
            , proof e == ItsSignatureThroughout
            , at /= enrolledAt (author signed)
            ] ->
            Left (UnshownInRoot at)
        | otherwise ->
            place footprint [] (History IntMap.empty Map.empty IntSet.empty IntSet.empty IntSet.empty)
    _ -> Left MisplacedRoot


-- | 一つ加える。すでにあれば変えない。
insert :: Footprint permission -> History permission -> Either Defect (History permission)
insert footprint history
    | Map.member (identity footprint) (numbers history) = Right history
    | Just missing <- nonEmpty [p | p <- parents, Map.notMember p (numbers history)] =
        Left (MissingParents missing)
    | otherwise = case lineage footprint of
        Root _ _ -> Left MisplacedRoot
        Events {} -> placed
        Merge _ -> several
        Resolution {} -> several
    where
        parents = parentsOf (lineage footprint)
        known = [n | p <- parents, Just n <- [Map.lookup p (numbers history)]]
        placed = place footprint known history
        several
            | length known < 2 = Left TooFewParents
            | related history known = Left RelatedParents
            | otherwise = placed


place
    :: Footprint permission -> [Number] -> History permission -> Either Defect (History permission)
place footprint parents (History es ns ends forks breaks)
    | Just signed <- signedBy (lineage footprint)
    , not (Set.isSubsetOf (signersOf signed) announced) =
        Left UnknownSigner
    | otherwise =
        Right
            History {
                entries = IntMap.insert number entry es
                , numbers = Map.insert (identity footprint) number ns
                , tips = IntSet.insert number (IntSet.difference ends above)
                , branched = IntSet.union forks (IntSet.difference above ends)
                , unchained = if parents == [number - 1] then breaks else IntSet.insert number breaks
                }
    where
        number = nextAfter es
        above = IntSet.fromList parents
        entry = Entry (identity footprint) (lineage footprint) parents announced
        own =
            Set.fromList
                [ Principal (identity footprint) at
                | (at, c) <- Map.toList (controlsOf (lineage footprint))
                , isEnrolment c
                ]
        isEnrolment = \case
            Enrol _ -> True
            EnrolForOneUse _ -> True
            _ -> False
        announced = Set.unions (own : [entryAnnounced e | p <- parents, Just e <- [IntMap.lookup p es]])


-- | 順に加える。親は子より先に並べる。加えられなかったものは、理由とともに返す。
fitting
    :: [Footprint permission] -> History permission -> (History permission, Map CommitId Defect)
fitting footprints history = foldl' admit (history, Map.empty) footprints
    where
        admit (h, bad) f = either (\defect -> (h, Map.insert (identity f) defect bad)) (,bad) (insert f h)


-- | 加えた順。
footprintsIn :: History permission -> [Footprint permission]
footprintsIn history = [Footprint (entryId e) (entryLineage e) | e <- IntMap.elems (entries history)]


size :: History permission -> Int
size = nextAfter . entries


-- | 0 から隙間なく番号を付けたものの、次の番号。数え直さない。
nextAfter :: IntMap a -> Number
nextAfter = maybe 0 ((+ 1) . fst) . IntMap.lookupMax


numberOf :: History permission -> CommitId -> Maybe Number
numberOf history = (`Map.lookup` numbers history)


idOf :: History permission -> Number -> Maybe CommitId
idOf history n = entryId <$> IntMap.lookup n (entries history)


lineageAt :: History permission -> Number -> Maybe (Lineage permission)
lineageAt history n = entryLineage <$> IntMap.lookup n (entries history)


parentNumbers :: History permission -> Number -> [Number]
parentNumbers history n = foldMap entryParents (IntMap.lookup n (entries history))


-- | 自分を含む祖先。番号が @floor'@ 以上のものだけをたどる。
reachable :: History permission -> Number -> [Number] -> IntSet
reachable history floor' = go IntSet.empty
    where
        go seen = \case
            [] -> seen
            n : rest
                | n < floor' || IntSet.member n seen -> go seen rest
                | otherwise -> go (IntSet.insert n seen) (parentNumbers history n <> rest)


ancestors :: History permission -> [Number] -> IntSet
ancestors history = reachable history 0


{- | 一つ目が、二つ目と同じか、その祖先か。

番号の大きい方から、一本道を一度に飛ばしてたどる。手間は、間にある分岐と統合の数に見合い、離れている長さによらない
（NFR-EYR-002）。
-}
isWithin :: History permission -> Number -> Number -> Bool
isWithin history old = go . IntSet.singleton
    where
        go frontier = case IntSet.maxView frontier of
            Just (n, rest)
                | n >= old ->
                    let
                        start = fromMaybe 0 (IntSet.lookupLE n (unchained history))
                    in
                        start <= old || go (foldl' (flip IntSet.insert) rest (parentNumbers history start))
            _ -> False


-- | @within@ のうち、@origins@ のどれかと、その子孫。
descendants :: History permission -> IntSet -> IntSet -> IntSet
descendants history origins within = IntSet.intersection within (foldl' reach origins [oldest + 1 .. size history - 1])
    where
        oldest = maybe (size history) fst (IntSet.minView origins)
        reach found n
            | any (`IntSet.member` found) (parentNumbers history n) = IntSet.insert n found
            | otherwise = found


related :: History permission -> [Number] -> Bool
related history ns = any (`IntSet.member` strict) ns
    where
        strict = reachable history (minimum ns) (foldMap (parentNumbers history) ns)


{- | @heads@ の祖先（自分を含む）のうち、@bases@ のどれの祖先でもないもの。

番号の大きい方からたどり、残りがすべて @bases@ の祖先になったら止まる。手間は、分かれた後の長さに見合う。
-}
beyond :: History permission -> [Number] -> [Number] -> IntSet
beyond history bases heads =
    go IntSet.empty (IntMap.fromListWith (||) ([(b, True) | b <- bases] <> [(h, False) | h <- heads]))
    where
        go found frontier
            | and frontier = found
            | otherwise = case IntMap.maxViewWithKey frontier of
                Nothing -> found
                Just ((n, shared), rest) ->
                    go
                        (if shared then found else IntSet.insert n found)
                        (foldl' (\m p -> IntMap.insertWith (||) p shared m) rest (parentNumbers history n))


{- | 渡した集合を、親を先に、並べられるもののうち識別子の小さい順に並べる（正準順、設計書 3.3）。
集合にない親は、すでに並んだものとして扱う。
-}
inOrder :: History permission -> IntSet -> [Number]
inOrder history members = go (Set.fromList (foldMap ready [n | (n, 0) <- IntMap.toList degrees])) degrees
    where
        inside n = filter (`IntSet.member` members) (parentNumbers history n)
        degrees = IntMap.fromSet (length . inside) members
        children = IntMap.fromListWith (<>) [(p, [n]) | n <- IntSet.toList members, p <- inside n]
        ready n = [(i, n) | Just i <- [idOf history n]]
        go queue left = case Set.minView queue of
            Nothing -> []
            Just ((_, n), rest) ->
                let
                    below = IntMap.findWithDefault [] n children
                    left' = foldl' (flip (IntMap.adjust (subtract 1))) left below
                    freed = [c | c <- below, IntMap.lookup c left' == Just 0]
                in
                    n : go (foldl' (flip Set.insert) rest (foldMap ready freed)) left'


{- | 分かれた先端の材料（FR-EYR-049）。@forkedFrom@ は、すべての先端に共通する祖先のうち最も新しいもの、
@sinceFork@ は、先端ごとの、共通の祖先より後のコミット（正準順）。
-}
data Divergence = Divergence {
    forkedFrom :: Set CommitId
    , sinceFork :: Map CommitId [CommitId]
    }
    deriving stock (Eq, Show)


divergence :: History permission -> [Number] -> Divergence
divergence history heads = Divergence (ids newest) (Map.fromList (foldMap branch heads))
    where
        reach = [(h, ancestors history [h]) | h <- heads]
        common = case map snd reach of
            [] -> IntSet.empty
            first : rest -> foldl' IntSet.intersection first rest
        newest =
            common `IntSet.difference` IntSet.fromList (foldMap (parentNumbers history) (IntSet.toList common))
        ids = Set.fromList . foldMap (toList . idOf history) . IntSet.toList
        branch h =
            [ (i, foldMap (toList . idOf history) (inOrder history (IntSet.difference own common)))
            | Just i <- [idOf history h]
            , Just own <- [lookup h reach]
            ]
