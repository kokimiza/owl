{- | ランダムな履歴の生成器。

正しい端末だけを真似るのではなく、古い親を選ぶ・失効した後も書く・規則に反する・権限なしに登録する・解決の指定を誤る、
といったコミットも混ぜる。採否の計算は、どの履歴にも同じ答えを返さなければならないからである。
-}
module Eyrie.Testing.Scenario
    ( Scenario (..)
    , Recorded (..)
    , Leaning (..)
    , scenario
    , smaller
    , shuffled
    , renamed
    , sampleId
    , founder
    , deputy
    , clerk
    , approver
    , reserve
    , sampleKey
    , founding
    )
where

import Data.Foldable (toList)
import Data.List (sortOn)
import Data.Map.Strict (Map)
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Set (Set)
import Test.QuickCheck

import Data.ByteString qualified as BS
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Eyrie
import Eyrie.Testing.Bank


-- | 書かれたコミット一つ。
data Recorded = Recorded {
    footprint :: Footprint Permission
    , events :: [Event]
    }
    deriving stock (Eq, Show)


-- | 根と、親を先に並べたコミット。
data Scenario = Scenario {
    root :: Recorded
    , later :: [Recorded]
    }
    deriving stock (Eq, Show)


{- | 混ぜる操作。入金・締め・請求 1 の消し込みは、落ちていたものが、後から足したもので通るようになる（残高が増える・件数が合う・
請求が現れる）。@OnlyLasting@ はそれを混ぜないので、落ちるようになったものは落ち続ける。
-}
data Leaning = Everything | OnlyLasting
    deriving stock (Eq, Show)


-- | 試験用の識別子。並びは、渡した数の順になる。
sampleId :: Int -> CommitId
sampleId n =
    fromMaybe
        (sampleId 0)
        ( commitId
            "sample/1"
            (BS.pack ([fromIntegral (n `div` 256 ^ k) | k <- [7, 6 .. 0 :: Int]] <> replicate 24 0))
        )


-- | 試験用の鍵の名前。
sampleKey :: Int -> KeyName
sampleKey n = fromMaybe (sampleKey 0) (keyName (BS.pack (fromIntegral n : replicate 15 0)))


founder, deputy, clerk, approver, reserve :: CommitId -> Principal
founder = (`Principal` 0)
deputy = (`Principal` 1)
clerk = (`Principal` 2)
approver = (`Principal` 3)
reserve = (`Principal` 4)


-- | 端末三つと、利用者一人と、一度だけ使える控えの鍵を登録し、口座 0 に 100、請求 0 に 100 を置く。
founding :: CommitId -> Recorded
founding i =
    Recorded
        ( Footprint
            i
            ( Root
                (Signed (founder i) Set.empty (Map.singleton (founder i) Set.empty))
                (Map.fromList (zip [0 ..] enrolments))
            )
        )
        ([Administer | _ <- enrolments] <> [Deposit 0 0 100, Bill 0 100])
    where
        enrolments =
            [ Enrol (Enrolment (Set.fromList ps) Nothing ItsSignature)
            | ps <- [[Write, Manage], [Write, Manage], [Write], [Approve]]
            ]
                <> [EnrolForOneUse (Set.fromList [Write, Manage])]


data Sketch = Sketch {
    drawn :: Map CommitId Recorded
    , order :: [CommitId]
    -- ^ 新しい順
    , principals :: Map CommitId (Map Principal (Set Permission))
    -- ^ そのコミットまでに登録されたもの
    }


scenario :: Leaning -> Gen Scenario
scenario leaning = do
    n <- sized \size' -> chooseInt (3, max 4 (min 24 (size' `div` 3 + 3)))
    ids <- distinctIds (n + 1)
    case ids of
        [] -> scenario leaning
        first : rest -> do
            let
                start' = founding first
            sketch <-
                go rest (Sketch (Map.singleton first start') [first] (Map.singleton first (enrolledBy start')))
            pure
                ( Scenario
                    start'
                    (foldMap (\i -> toList (Map.lookup i (drawn sketch))) (drop 1 (reverse (order sketch))))
                )
    where
        go [] sketch = pure sketch
        go (i : is) sketch = do
            written <- commit leaning sketch i
            go is (record written sketch)


distinctIds :: Int -> Gen [CommitId]
distinctIds n = do
    found <- Set.fromList <$> vectorOf (2 * n + 2) (chooseInt (0, 1_000_000))
    map sampleId . take n <$> shuffle (Set.toList found)


enrolledBy :: Recorded -> Map Principal (Set Permission)
enrolledBy w =
    Map.fromList
        [ (Principal (identity (footprint w)) at, permissions)
        | (at, c) <- Map.toList (controlsOf (lineage (footprint w)))
        , Just permissions <- [granted c]
        ]
    where
        granted = \case
            Enrol e -> Just (grants e)
            EnrolForOneUse permissions -> Just permissions
            _ -> Nothing


record :: Recorded -> Sketch -> Sketch
record w sketch =
    Sketch
        (Map.insert i w (drawn sketch))
        (i : order sketch)
        ( Map.insert
            i
            (Map.unions (enrolledBy w : [ps | p <- parents, Just ps <- [Map.lookup p (principals sketch)]]))
            (principals sketch)
        )
    where
        i = identity (footprint w)
        parents = parentsOf (lineage (footprint w))


parentsIn :: Sketch -> CommitId -> [CommitId]
parentsIn sketch i = foldMap (parentsOf . lineage . footprint) (Map.lookup i (drawn sketch))


ancestry :: Sketch -> [CommitId] -> Set CommitId
ancestry sketch = go Set.empty
    where
        go seen = \case
            [] -> seen
            i : is
                | Set.member i seen -> go seen is
                | otherwise -> go (Set.insert i seen) (parentsIn sketch i <> is)


commit :: Leaning -> Sketch -> CommitId -> Gen Recorded
commit leaning sketch i = do
    let
        tips =
            Set.toList
                ( Set.difference
                    (Map.keysSet (drawn sketch))
                    (foldMap (Set.fromList . parentsIn sketch) (order sketch))
                )
    parent <- frequency [(3, elements tips), (2, elements (order sketch))]
    apart <- antichain sketch tips
    frequency
        ( [ (11, business leaning sketch i parent)
          , (4, administer sketch i parent)
          , (3, recover' sketch i parent)
          ]
            <> [(4, pure (Recorded (Footprint i (Merge (Set.fromList apart))) [])) | length apart > 1]
            <> [(3, resolving sketch i apart) | length apart > 1]
        )


-- | 親子関係のない二つか三つ。
antichain :: Sketch -> [CommitId] -> Gen [CommitId]
antichain sketch tips = do
    anywhere <- frequency [(4, pure False), (1, pure True)]
    k <- frequency [(4, pure 2), (1, pure 3)]
    take k . foldl' pick [] . take 8 <$> shuffle (if anywhere then order sketch else tips)
    where
        pick chosen x
            | any (related x) chosen = chosen
            | otherwise = chosen <> [x]
        related a b = Set.member a (ancestry sketch [b]) || Set.member b (ancestry sketch [a])


signer :: Sketch -> [CommitId] -> Set Permission -> Gen (Signed Permission)
signer sketch parents needed = do
    who <- frequency ([(9, elements suited) | not (null suited)] <> [(1, elements (Map.keys everyone))])
    user <- frequency ([(3, pure Nothing)] <> [(1, Just <$> elements users) | not (null users)])
    -- 署名の要る主体に、署名なしで頼るものも混ぜる
    asked <- frequency [(5, pure (Set.singleton Approve)), (1, pure Set.empty)]
    signs <- frequency [(5, pure True), (1, pure False)]
    pure
        ( Signed
            who
            (Set.fromList [u | signs, Just u <- [user], u /= who])
            (Map.fromList ([(who, needed)] <> [(u, asked) | Just u <- [user], u /= who]))
        )
    where
        everyone = Map.unions [ps | p <- parents, Just ps <- [Map.lookup p (principals sketch)]]
        suited =
            Map.keys
                ( Map.filter
                    (\ps -> Set.isSubsetOf needed ps && Set.member Write ps)
                    (Map.withoutKeys everyone (reserves sketch parents))
                )
        users = Map.keys (Map.filter (== Set.singleton Approve) everyone)


business :: Leaning -> Sketch -> CommitId -> CommitId -> Gen Recorded
business leaning sketch i parent = do
    signed <- signer sketch [parent] (Set.singleton Write)
    amount <- elements [10, 30, 60, 60]
    month <- chooseInt (0, 2)
    event <-
        frequency
            ( [ (4, pure (Withdrawal month 0 amount))
              , (4, pure (Settle 0 amount))
              , (2, Rename 0 <$> chooseInt (1, 3))
              , (2, pure (Bill 1 amount))
              , (1, pure (Withdrawal month 0 1000))
              ]
                <> ( if leaning == Everything
                        then
                            [ (5, pure (Deposit month 0 amount))
                            , (2, Close month <$> frequency [(3, pure (seen month)), (1, chooseInt (0, 3))])
                            ]
                        else []
                   )
            )
    pure (Recorded (Footprint i (Events parent signed Map.empty)) [event])
    where
        seen month =
            length
                [ ()
                | a <- Set.toList (ancestry sketch [parent])
                , Just w <- [Map.lookup a (drawn sketch)]
                , e <- events w
                , case e of
                    Deposit m _ _ -> m == month
                    Withdrawal m _ _ -> m == month
                    _ -> False
                ]


administer :: Sketch -> CommitId -> CommitId -> Gen Recorded
administer sketch i parent = do
    signed <- signer sketch [parent] (Set.singleton Manage)
    target <- elements (Map.keys everyone)
    how <- frequency [(4, pure ItsSignature), (1, pure NoProof), (2, pure ItsSignatureThroughout)]
    shown <- frequency [(4, pure True), (1, pure False)]
    ps <- Set.fromList <$> sublistOf [Write, Manage]
    control <-
        frequency
            [ (3, pure (Revoke target))
            , (2, pure (Withdraw target (if Set.null ps then Set.singleton Write else ps)))
            , (2, pure (Enrol (Enrolment (Set.insert Write ps) Nothing how)))
            , (3, pure (Enrol (Enrolment (Set.insert Write ps) (Just target) how)))
            , (1, pure (EnrolForOneUse ps))
            , (3, Entrust . sampleKey <$> chooseInt (0, 4) <*> recipients)
            ]
    let
        -- 登録した本人の署名があるものと、ないもの
        newcomer = Set.fromList [Principal i 0 | shown, Enrol e <- [control], proof e == ItsSignatureThroughout]
        together = signed {cosigners = cosigners signed <> newcomer}
    disguise <- disguised
    pure
        (Recorded (Footprint i (Events parent together (Map.singleton 0 control))) (Administer : disguise))
    where
        everyone = foldMap id (Map.lookup parent (principals sketch))
        recipients = Set.fromList . map Enrolled <$> sublistOf (Map.keys everyone)


-- | 権限は足りるのに、規則が断る記録にする。登録や鍵の受け渡しを、断られる記録に紛れ込ませる。
disguised :: Gen [Event]
disguised = frequency [(12, pure []), (1, pure [Deposit 0 0 0])]


-- | 一度だけ使える主体。
reserves :: Sketch -> [CommitId] -> Set Principal
reserves sketch parents =
    Set.fromList
        [ Principal a at
        | a <- Set.toList (ancestry sketch parents)
        , Just w <- [Map.lookup a (drawn sketch)]
        , (at, EnrolForOneUse _) <- Map.toList (controlsOf (lineage (footprint w)))
        ]


-- | 控えの鍵での復旧。使い切ったものを使う・後継を忘れる・ほかの主体にも頼る、も混ぜる。
recover' :: Sketch -> CommitId -> CommitId -> Gen Recorded
recover' sketch i parent = do
    who <- elements (Set.toList (reserves sketch [parent]))
    target <- elements (Map.keys everyone)
    faithful <- frequency [(6, pure True), (1, pure False)]
    alone <- frequency [(6, pure True), (1, pure False)]
    key <- sampleKey <$> chooseInt (0, 4)
    let
        rights = Set.fromList [Write, Manage]
        controls =
            [EnrolForOneUse rights | faithful]
                <> [ Enrol (Enrolment rights Nothing ItsSignature)
                   , Revoke target
                   , Entrust key (Set.fromList (map EnrolledHere [0, 1]))
                   ]
        relied = Map.fromList ((who, Set.singleton Manage) : [(target, Set.empty) | not alone])
    disguise <- disguised
    pure
        ( Recorded
            (Footprint i (Events parent (Signed who Set.empty relied) (Map.fromList (zip [0 ..] controls))))
            ([Administer | _ <- controls] <> disguise)
        )
    where
        everyone = foldMap id (Map.lookup parent (principals sketch))


resolving :: Sketch -> CommitId -> [CommitId] -> Gen Recorded
resolving sketch i apart = do
    signed <- signer sketch apart (Set.singleton Write)
    seeds <- sublistOf (Set.toList (Set.difference inside shared))
    exact <- frequency [(5, pure True), (1, pure False)]
    let
        drops =
            if exact
                then Set.filter (\c -> any (`Set.member` ancestry sketch [c]) seeds) inside
                else Set.fromList (take 1 seeds)
    pure (Recorded (Footprint i (Resolution (Set.fromList apart) drops signed)) [])
    where
        inside = ancestry sketch apart
        shared = foldr1' [ancestry sketch [a] | a <- apart]
        foldr1' sets = maybe Set.empty (\s -> foldl' Set.intersection s sets) (listToMaybe sets)


-- | 子のないコミットを一つ除いた履歴。反例を縮めるために使う。
smaller :: Scenario -> [Scenario]
smaller s =
    [ s {later = filter ((/= i) . identity . footprint) (later s)}
    | w <- later s
    , let
        i = identity (footprint w)
    , all (notElem i . parentsOf . lineage . footprint) (later s)
    ]


-- | 親が先という条件だけを守った、別の届き方。
shuffled :: Scenario -> Gen Scenario
shuffled s = do
    priorities <- vectorOf (length (later s)) (chooseInt (0, 1_000_000))
    pure
        s {
            later =
                go (Set.singleton (identity (footprint (root s)))) (map snd (sortOn fst (zip priorities (later s))))
            }
    where
        go _ [] = []
        go here waiting = case break (ready here) waiting of
            (before, w : after) -> w : go (Set.insert (identity (footprint w)) here) (before <> after)
            (_, []) -> []
        ready here w = all (`Set.member` here) (parentsOf (lineage (footprint w)))


-- | 識別子だけを付け替える。書き手は、本文を少し変えて識別子を選び直せるので、これで採否が変わってはならない（FR-EYR-117）。
renamed :: (CommitId -> CommitId) -> Scenario -> Scenario
renamed f s = Scenario (one (root s)) (map one (later s))
    where
        one w = w {footprint = Footprint (f (identity (footprint w))) (through (lineage (footprint w)))}
        through = \case
            Root signed controls -> Root (sign signed) (control <$> controls)
            Events parent signed controls -> Events (f parent) (sign signed) (control <$> controls)
            Merge parents -> Merge (Set.map f parents)
            Resolution parents drops signed -> Resolution (Set.map f parents) (Set.map f drops) (sign signed)
        principal (Principal i at) = Principal (f i) at
        sign (Signed who with relied) = Signed (principal who) (Set.map principal with) (Map.mapKeys principal relied)
        control = \case
            Enrol e -> Enrol e {succeeds = principal <$> succeeds e}
            Revoke p -> Revoke (principal p)
            Withdraw p ps -> Withdraw (principal p) ps
            EnrolForOneUse ps -> EnrolForOneUse ps
            Entrust key to -> Entrust key (Set.map recipient to)
        recipient = \case
            Enrolled p -> Enrolled (principal p)
            EnrolledHere at -> EnrolledHere at
