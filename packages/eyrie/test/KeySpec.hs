-- | 書くのに使ってよい鍵（FR-EYR-130・131）。盗まれた端末が鍵を配る時点と、届く順を変えて試す。
module KeySpec (spec) where

import Control.Monad (foldM)
import Data.Map.Strict (Map)
import Data.Set (Set)
import Test.Hspec
import Test.QuickCheck

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Definition
import Eyrie
import Eyrie.Testing.Bank
import Eyrie.Testing.Scenario
import Support


a, b, c, r :: Principal
a = founder origin
b = deputy origin
c = clerk origin
r = reserve origin


handing :: Int -> [Principal] -> Control Permission
handing k = Entrust (sampleKey k) . Set.fromList . map Enrolled


-- | その主体が、最後のコミットを書くのに使える鍵の番号。
usable :: [Recorded] -> [(Principal, Int)] -> IO [[Int]]
usable = usableChoosing Map.empty


-- | そのうち、書くときに選ぶ鍵の番号。
writing :: [Recorded] -> [(Principal, Int)] -> IO [[Int]]
writing ws asked = do
    e <- evaluation <$> receive ws (founding origin)
    pure
        [[k | k <- [0 .. 9], Set.member (sampleKey k) (currentKeys who (sampleId i) e)] | (who, i) <- asked]


usableChoosing :: Map Principal CommitId -> [Recorded] -> [(Principal, Int)] -> IO [[Int]]
usableChoosing choice ws asked = do
    e <- evaluation <$> receiveChoosing choice ws (founding origin)
    pure
        [[k | k <- [0 .. 9], Set.member (sampleKey k) (safeKeys who (sampleId i) e)] | (who, i) <- asked]


judged :: [Recorded] -> [Int] -> IO [Maybe Verdict]
judged ws is = do
    e <- evaluation <$> receive ws (founding origin)
    pure [verdictOf <$> judgementOf e (sampleId i) | i <- is]


spec :: Spec
spec = do
    traceable
    usableKeys


-- | 利用側の規則が、失効した者の登録したものと、鍵の渡し先を、祖先だけから確かめるのに使う。
traceable :: Spec
traceable = describe "FR-EYR-147 登録した者と、鍵を持つ者" do
    it "names the author of every enrolment, the root and revoked ones included" do
        authority <-
            authorityAfter 2 [control 1 origin b (enrolling Nothing), control 2 (sampleId 1) a (Revoke b)]
        Map.restrictKeys (introducers authority) (Set.fromList [a, b, Principal (sampleId 1) 0])
            `shouldBe` Map.fromList [(a, a), (b, a), (Principal (sampleId 1) 0, b)]
    it "says nothing of what the commit could not have known" do
        authority <-
            authorityAfter 2 [control 1 origin b (enrolling Nothing), control 2 origin a (Revoke b)]
        Map.lookup (Principal (sampleId 1) 0) (introducers authority) `shouldBe` Nothing
    it "lists the giver and the receivers of a key, joined over several handings" do
        authority <-
            authorityAfter 2 [control 1 origin a (handing 1 [b]), control 2 (sampleId 1) b (handing 1 [c])]
        keyHolders authority `shouldBe` Map.singleton (sampleKey 1) (Set.fromList [a, b, c])
    where
        enrolling old = Enrol (Enrolment (Set.singleton Write) old ItsSignature)
        authorityAfter n ws = do
            e <- evaluation <$> receive ws (founding origin)
            maybe (fail "no authority") pure (authorityOf e (sampleId n))


usableKeys :: Spec
usableKeys = describe "FR-EYR-131 書くのに使う鍵" do
    it "is one that was handed to the writer, by the record" $
        usable [control 1 origin a (handing 1 [a, c])] [(a, 1), (c, 1), (b, 1)]
            `shouldReturn` [[1], [1], []]
    it "is lost to everyone when one who holds it is revoked, until a new one is handed out" do
        let
            given = control 1 origin a (handing 1 [a, b, c])
            bare = control 2 (sampleId 1) a (Revoke b)
            renewed = controls 2 (sampleId 1) a [Revoke b, handing 2 [a, c]]
        usable [given, bare] [(a, 2), (c, 2)] `shouldReturn` [[], []]
        usable [given, renewed] [(a, 2), (c, 2)] `shouldReturn` [[2], [2]]
        -- 失効が並行していても同じ
        usable [given, control 2 origin a (Revoke b)] [(a, 1), (c, 1)] `shouldReturn` [[], []]
    it "is never one that the revoked device made, handed out before, beside or after its revocation" do
        let
            revoking parent = controls 1 parent a [Revoke b, handing 1 [a, c]]
            fake i parent = control i parent b (handing 7 [a, c])
        usable [fake 2 origin, revoking (sampleId 2)] [(a, 1), (c, 1)] `shouldReturn` [[1], [1]]
        usable [revoking origin, fake 2 origin] [(a, 1), (c, 1)] `shouldReturn` [[1], [1]]
        usable [fake 2 origin, revoking origin] [(a, 1), (c, 1)] `shouldReturn` [[1], [1]]
        usable [revoking origin, fake 2 (sampleId 1)] [(a, 1), (c, 1)] `shouldReturn` [[1], [1]]
    it "is not one that a revoked device made and another device handed on" do
        let
            ws = [control 1 origin b (handing 7 [a]), control 2 (sampleId 1) a (handing 7 [c])]
        usable ws [(c, 2)] `shouldReturn` [[7]]
        usable (ws <> [control 3 origin a (Revoke b)]) [(a, 2), (c, 2)] `shouldReturn` [[], []]
    it "FR-EYR-144 is not one that only a commit refused by the rule handed out" do
        let
            bad i k to = refusedByRule (sampleId i) [(0, handing k to)]
            only = bad 1 1 [a, c]
        judged [only] [1] `shouldReturn` [Just (Wrong NotPositive)]
        usable [only, entry 2 (sampleId 1) c [Deposit 1 1 5]] [(a, 2), (c, 2)] `shouldReturn` [[], []]
        -- 採用された記録がもう一つあれば使える。断られた記録が余計に渡した相手も、持つ者に数え続ける
        let
            twice = [only, control 2 (sampleId 1) a (handing 1 [a, c]), control 3 (sampleId 2) a (Revoke b)]
        usable twice [(a, 3), (c, 3)] `shouldReturn` [[1], [1]]
        usable (bad 1 1 [a, b, c] : drop 1 twice) [(a, 3), (c, 3)] `shouldReturn` [[], []]
    it "FR-EYR-144 is not one that was handed to a principal enrolled only by a refused commit" do
        let
            device = Enrol (Enrolment (Set.fromList [Write, Manage]) Nothing ItsSignature)
            given = control 1 origin a (handing 1 [a, c])
            -- 断られた登録に、これまでの鍵を渡す操作が付いている
            leaking =
                refusedByRule'
                    (sampleId 2)
                    (sampleId 1)
                    [(0, device), (1, Entrust (sampleKey 1) (Set.singleton (EnrolledHere 0)))]
            smuggled = Principal (sampleId 2) 0
        judged [given, leaking] [2] `shouldReturn` [Just (Wrong NotPositive)]
        usable [given, leaking] [(a, 1), (c, 1)] `shouldReturn` [[], []]
        -- 新しい鍵を渡せば書ける。その渡し先に、断られた登録の主体は入れられない
        usable [given, leaking, control 3 (sampleId 2) a (handing 2 [a, c])] [(a, 3), (c, 3)]
            `shouldReturn` [[2], [2]]
        judged [given, leaking, control 3 (sampleId 2) a (handing 2 [a, c, smuggled])] [3]
            `shouldReturn` [Just Rootless]
    it "is not spoilt by what a revoked device says of it afterwards" do
        let
            ws = [controls 1 origin a [Revoke b, handing 1 [a, c]], control 2 origin b (handing 1 [b])]
        judged ws [2] `shouldReturn` [Just Beyond]
        usable ws [(a, 1), (c, 1)] `shouldReturn` [[1], [1]]
    it "FR-EYR-130 is handed on only by one who holds it, and only to those enrolled" do
        let
            given = control 1 origin a (handing 1 [a, c])
        judged
            [ given
            , control 2 (sampleId 1) b (handing 1 [b])
            , control 3 (sampleId 1) a (handing 1 [b])
            , control 4 (sampleId 1) a (handing 2 [Principal (sampleId 9) 0])
            , control 5 (sampleId 1) a (Entrust (sampleKey 2) (Set.singleton (EnrolledHere 0)))
            ]
            [2, 3, 4, 5]
            `shouldReturn` [Just Refused, Just In, Just Refused, Just Refused]
    it "FR-EYR-132 is new after a recovery, and the one given to the spent principal is not used again" do
        let
            ws =
                [ control 1 origin a (handing 1 [a, c, r])
                , recovery 2 (sampleId 1) r (sampleKey 2) [Revoke b]
                ]
            device = Principal (sampleId 2) 1
        -- 復旧のコミットそのものも、新しい鍵で書ける
        usable ws [(r, 2), (device, 2), (a, 2), (c, 2)] `shouldReturn` [[2], [2], [], []]
        usable (take 1 ws) [(a, 1), (c, 1)] `shouldReturn` [[1], [1]]
    it "FR-EYR-132 is not one from the other side, while a recovery used twice is unsettled" do
        let
            mine = recovery 1 origin r (sampleKey 1) []
            theirs = recovery 2 origin r (sampleKey 2) []
            -- 盗んだ者の端末が、どちらにも残っている端末に鍵を渡す
            bait = control 3 (sampleId 2) (Principal (sampleId 2) 1) (handing 2 [a, c])
            given = control 4 (sampleId 1) (Principal (sampleId 1) 1) (handing 1 [a, c])
        usable [mine, theirs, bait, given] [(a, 4), (a, 3), (a, 0)] `shouldReturn` [[1], [2], []]
        usableChoosing (Map.singleton r (sampleId 1)) [mine, theirs, bait, given] [(a, 4)]
            `shouldReturn` [[1]]
    it "is not one that a newer key has replaced, though nobody was revoked" do
        let
            first' = control 1 origin a (handing 1 [a, c])
            rotated old new = [control 1 origin a (handing old [a, c]), control 2 (sampleId 1) a (handing new [a, c])]
        -- 名前の大小によらない
        writing (rotated 1 2) [(a, 2), (c, 2)] `shouldReturn` [[2], [2]]
        writing (rotated 2 1) [(a, 2), (c, 2)] `shouldReturn` [[1], [1]]
        -- 古い鍵を後から渡し直しても、新しくはならない。同じ記録で一緒に渡しても同じである
        writing (rotated 1 2 <> [control 3 (sampleId 2) a (handing 1 [b])]) [(a, 3)] `shouldReturn` [[2]]
        writing [first', controls 2 (sampleId 1) a [handing 1 [b], handing 2 [a, b, c]]] [(a, 2), (b, 2)]
            `shouldReturn` [[2], [2]]
        -- 並行して作った鍵は、どちらも使える
        writing (rotated 1 2 <> [control 3 (sampleId 1) a (handing 3 [a, c])]) [(c, 2)]
            `shouldReturn` [[2, 3]]
        -- 新しい鍵を持つ者が失効すれば、古い鍵に戻る。渡されていない者は、持っている鍵で書く
        writing
            [first', control 2 (sampleId 1) a (handing 2 [a, b, c]), control 3 (sampleId 2) a (Revoke b)]
            [(c, 3)]
            `shouldReturn` [[1]]
        writing [first', control 2 (sampleId 1) a (handing 2 [a])] [(a, 2), (c, 2)]
            `shouldReturn` [[2], [1]]
    it "is left whenever a safe one is" $
        withNumTests 4000 $
            checkCoverage $
                forAllShrink (scenario Everything) smaller \s ->
                    let
                        e = settled s
                        both = [(safeKeys p i e, currentKeys p i e) | i <- Map.keys (judgements e), p <- everyoneIn s]
                    in
                        cover 15 (any (not . Set.null . fst) both) "usable"
                            $ cover 0.3 (any (\(safe, now) -> safe /= now) both) "replaced"
                            $ conjoin
                                [ counterexample (show pair) (now `Set.isSubsetOf` safe && Set.null now == Set.null safe)
                                | pair@(safe, now) <- both
                                ]
    it "agrees with the definition written out plainly" $
        withNumTests 1500 $
            checkCoverage $
                forAllShrink (scenario Everything) smaller \s ->
                    let
                        e = settled s
                        expected = fitting (define Map.empty s)
                        askedOf = [(p, i) | i <- Map.keys (judgements e), p <- everyoneIn s]
                        found = [safeKeys p i e | (p, i) <- askedOf]
                    in
                        cover 15 (not (all Set.null found)) "usable" $
                            found === [expected p i | (p, i) <- askedOf]
    it "is never known to a device revoked by what the writer knows" $
        withNumTests 1500 $
            checkCoverage $
                forAll theft \t ->
                    forAll (shuffled (stolen t)) \arrived ->
                        let
                            e = settled arrived
                            open =
                                [ (i, k)
                                | (i, who) <- honestAfter t
                                , k <- Set.toList (safeKeys who i e)
                                , Set.member b (Map.findWithDefault Set.empty k (knownBy t))
                                ]
                            usableAfter = [() | (i, who) <- honestAfter t, not (Set.null (safeKeys who i e))]
                        in
                            cover 40 (not (null usableAfter)) "a key is left to write with"
                                $ cover 40 (fakes t > 1) "the thief handed out keys"
                                $ open === []


everyoneIn :: Scenario -> [Principal]
everyoneIn s =
    [ Principal (identity (footprint w)) at
    | w <- root s : later s
    , (at, granted) <- Map.toList (controlsOf (lineage (footprint w)))
    , case granted of
        Enrol _ -> True
        EnrolForOneUse _ -> True
        _ -> False
    ]


-- | 端末 b が盗まれる履歴。正しい端末は、自分の見ている範囲で使ってよい鍵だけを渡す。
data Theft = Theft {
    stolen :: Scenario
    , knownBy :: Map KeyName (Set Principal)
    -- ^ その鍵の中身を、本当に知っている者
    , honestAfter :: [(CommitId, Principal)]
    -- ^ 失効を知った後に、正しい端末が書いたコミット
    , fakes :: Int
    }
    deriving stock Show


theft :: Gen Theft
theft = do
    steps <- chooseInt (6, 14)
    foldM act (Theft (Scenario (founding origin) []) Map.empty [] 0) [1 .. steps]
    where
        act t i = do
            let
                s = stolen t
                e = settled s
                written = Map.keys (judgements e)
                seenAt parent = settled s {later = [w | w <- later s, Set.member (identity (footprint w)) (upTo s parent)]}
                revokedAt parent = maybe False (not . isActive b) (authorityOf e parent)
                fresh = sampleKey (100 + i)
                putting w known honest faked =
                    pure
                        t {
                            stolen = s {later = later s <> [w]}
                            , knownBy = Map.unionWith Set.union (knownBy t) known
                            , honestAfter =
                                honestAfter t <> [(sampleId i, who) | Just who <- [honest], revokedAt parentOf || revokes w]
                            , fakes = fakes t + faked
                            }
                    where
                        parentOf = case parentsOf (lineage (footprint w)) of
                            p : _ -> p
                            [] -> origin
            parent <- elements written
            who <- elements [a, c]
            to <- Set.fromList <$> sublistOf [a, b, c]
            let
                view = seenAt parent
                gone = revokedAt parent
                -- 正しい端末は、失効を知っていれば、失効した端末には渡さない
                fair = if gone then Set.delete b to else to
                knownTo k = Map.findWithDefault Set.empty k (knownBy t)
                heldBy p = [k | k <- Set.toList (safeKeys p parent view), Set.member p (knownTo k)]
                thievesKeys = [k | (k, ps) <- Map.toList (knownBy t), Set.member b ps]
            frequency $
                [
                    ( 3
                    , putting
                        (control i parent a (Entrust fresh (Set.map Enrolled fair)))
                        (Map.singleton fresh (Set.insert a fair))
                        (Just a)
                        0
                    )
                , (3, putting (entry i parent who [Bill i 10]) Map.empty (Just who) 0)
                ,
                    ( 3
                    , putting
                        (control i parent b (Entrust fresh (Set.map Enrolled to)))
                        (Map.singleton fresh (Set.insert b to))
                        Nothing
                        1
                    )
                ,
                    ( if gone then 0 else 3
                    , putting
                        (controls i parent a [Revoke b, Entrust fresh (Set.fromList [Enrolled a, Enrolled c])])
                        (Map.singleton fresh (Set.fromList [a, c]))
                        (Just a)
                        0
                    )
                ]
                    <> [ ( 4
                         , do
                            k <- elements (heldBy a)
                            putting
                                (control i parent a (Entrust k (Set.map Enrolled fair)))
                                (Map.singleton k (Set.insert a fair))
                                (Just a)
                                0
                         )
                       | not (null (heldBy a))
                       ]
                    <> [ ( 2
                         , do
                            k <- elements thievesKeys
                            putting (control i parent b (Entrust k (Set.map Enrolled to))) (Map.singleton k to) Nothing 1
                         )
                       | not (null thievesKeys)
                       ]
        revokes w = or [True | Revoke _ <- Map.elems (controlsOf (lineage (footprint w)))]
        upTo s i =
            Set.insert
                i
                ( foldMap
                    (foldMap (upTo s) . parentsOf . lineage . footprint)
                    [w | w <- later s, identity (footprint w) == i]
                )
