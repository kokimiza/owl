-- | 一度だけ使える主体（FR-EYR-132）。控えの鍵を盗まれた場面と、並行して使われた場面。
module OneUseSpec (spec) where

import Data.Map.Strict (Map)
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


rights :: Control Permission
rights = Enrol (Enrolment (Set.fromList [Write, Manage]) Nothing ItsSignature)


successor :: Control Permission
successor = EnrolForOneUse (Set.fromList [Write, Manage])


-- | 復旧が登録した、次の控えの鍵と、新しい端末。
next, device :: Int -> Principal
next i = Principal (sampleId i) 0
device i = Principal (sampleId i) 1


-- | 復旧の形は正しいが、規則が断るもの。
refusedUse :: Int -> CommitId -> Principal -> KeyName -> Recorded
refusedUse i parent who key = Recorded f [Deposit 1 1 (-1)]
    where
        Recorded f _ = recovery i parent who key []


judging :: Map Principal CommitId -> [Recorded] -> [Int] -> IO [(Int, Maybe Verdict)]
judging choice ws is = do
    e <- evaluation <$> receiveChoosing choice ws (founding origin)
    pure [(i, verdictOf <$> judgementOf e (sampleId i)) | i <- is]


shouldJudge :: [Recorded] -> [(Int, Verdict)] -> Expectation
shouldJudge ws expected =
    judging Map.empty ws (map fst expected) `shouldReturn` [(i, Just v) | (i, v) <- expected]


isConflicted :: Reading state violation -> Bool
isConflicted = \case
    Conflicted _ -> True
    Agreed _ _ -> False


spec :: Spec
spec = describe "FR-EYR-132 一度だけ使える主体" do
    it "enrols a device and its successor, and can never be used again by one who knows of it" $
        [ recovery 1 origin r (sampleKey 1) [Revoke a]
        , entry 2 (sampleId 1) (device 1) [Bill 2 10]
        , recovery 3 (sampleId 2) r (sampleKey 2) []
        , recovery 4 (sampleId 2) (next 1) (sampleKey 2) []
        , entry 5 (sampleId 1) a [Bill 5 10]
        ]
            `shouldJudge` [(1, In), (2, In), (3, Refused), (4, In), (5, Refused)]
    it "is refused without exactly one successor, or together with another principal" $
        [ controls 1 origin r [rights]
        , controls 2 origin r [successor, successor, rights]
        , entry 3 origin r [Bill 3 10]
        , resolutionOf 4 [1, 2] [] r
        , Recorded
            ( Footprint
                (sampleId 5)
                (Events origin (signedAs r [(r, [Manage]), (b, [])]) (Map.fromList [(0, successor)]))
            )
            [Administer]
        , Recorded
            ( Footprint
                (sampleId 6)
                (Events origin (signedAs b [(b, [Manage]), (r, [Manage])]) (Map.fromList [(0, successor)]))
            )
            [Administer]
        , controls 7 origin r [successor]
        ]
            `shouldJudge` ([(i, Refused) | i <- [1 .. 6]] <> [(7, In)])
    it
        "cannot be revoked, narrowed, succeeded or added by a stolen device, which would leave no way to recover"
        do
            [ control 1 origin b (Revoke r)
                , control 2 origin b (Withdraw r (Set.singleton Manage))
                , control 3 origin b (Enrol (Enrolment (Set.singleton Write) (Just r) ItsSignature))
                , control 4 origin b successor
                , recovery 5 (sampleId 1) r (sampleKey 1) []
                ]
                `shouldJudge` [(1, Refused), (2, Refused), (3, Refused), (4, Refused), (5, In)]
            -- 使い切ったものも同じ
            [recovery 1 origin r (sampleKey 1) [], control 2 (sampleId 1) b (Revoke r)]
                `shouldJudge` [(1, In), (2, Refused)]
    it "keeps the recovery, whatever the stolen devices revoke beside it" $
        [ control 1 origin b (Revoke a)
        , control 2 origin a (Revoke b)
        , recovery 3 origin r (sampleKey 1) [Revoke a, Revoke b]
        , entry 4 (sampleId 3) (device 3) [Bill 4 10]
        , control 5 (sampleId 1) b (Revoke c)
        ]
            `shouldJudge` [(3, In), (4, In)]
    describe "when it is used twice beside each other" do
        let
            -- 片方は本人、もう片方は控えの鍵を盗んだ者。記録からは見分けられない
            mine = recovery 1 origin r (sampleKey 1) [Revoke b]
            theirs = recovery 2 origin r (sampleKey 2) [Revoke a]
            onEach = [entry 3 (sampleId 1) (device 1) [Bill 3 10], entry 4 (sampleId 2) (device 2) [Bill 4 10]]
            both = [mine, theirs] <> onEach
        it "takes neither for the owner, names the two, and joins nothing across them" do
            e <- evaluation <$> receive both (founding origin)
            contested e `shouldBe` Map.singleton r (Set.fromList (map sampleId [1, 2]))
            isConflicted (reading e) `shouldBe` True
            (both <> [mergeOf 5 [3, 4], resolutionOf 6 [3, 4] [2, 4] (device 1)])
                `shouldJudge` [(1, In), (2, In), (3, In), (4, In), (5, Unjoined), (6, Unjoined)]
        it "keeps only the one a person chose, in whichever order they arrive" do
            let
                choice = Map.singleton r (sampleId 1)
                expected = [(1, Just In), (2, Just Refused), (3, Just In), (4, Just Refused), (5, Just In)]
                -- 選ばれなかった方が失効させた端末は、失効していない
                known = [entry 5 (sampleId 3) a [Bill 5 10]]
            judging choice (both <> known) [1 .. 5] `shouldReturn` expected
            judging choice ([theirs, mine] <> reverse onEach <> known) [1 .. 5] `shouldReturn` expected
            e <- evaluation <$> receiveChoosing choice (both <> known) (founding origin)
            contested e `shouldBe` Map.empty
            isConflicted (reading e) `shouldBe` False
        it "does not let the other one take the book back later with the key it enrolled" do
            let
                retaken = [recovery 5 (sampleId 4) (next 2) (sampleKey 3) [Revoke b]]
            judging (Map.singleton r (sampleId 1)) (both <> retaken) [3, 5]
                `shouldReturn` [(3, Just In), (5, Just Refused)]
    describe "FR-EYR-145 when the rule refused the commit that used it" do
        let
            broken = refusedUse 1 origin r (sampleKey 1)
            anew parent = recovery 3 parent r (sampleKey 3) []
            choice = Map.singleton r (sampleId 3)
        it "leaves the old one usable from the adopted heads, and the new device can go on" do
            let
                ws = [broken, anew origin, entry 4 (sampleId 3) (device 3) [Bill 4 10]]
            judging Map.empty ws [1, 3, 4]
                `shouldReturn` [(1, Just (Wrong NotPositive)), (3, Just In), (4, Just In)]
            e <- evaluation <$> receive ws (founding origin)
            adoptedHeads e `shouldBe` Set.singleton (sampleId 4)
            isConflicted (reading e) `shouldBe` False
            Set.member (sampleKey 3) (safeKeys (device 3) (sampleId 4) e) `shouldBe` True
            -- 二度使われたことは、知らせ続ける
            contested e `shouldBe` Map.singleton r (Set.fromList (map sampleId [1, 3]))
        it "does not let its successor be used" $
            judging Map.empty [broken, recovery 2 (sampleId 1) (next 1) (sampleKey 2) []] [2]
                `shouldReturn` [(2, Just Rootless)]
        it "makes the old one usable even above it, once a person chooses the new use" do
            let
                ws = [broken, entry 2 (sampleId 1) a [Bill 2 10], anew (sampleId 2)]
            judging Map.empty ws [2, 3] `shouldReturn` [(2, Just In), (3, Just Refused)]
            judging choice ws [1, 2, 3] `shouldReturn` [(1, Just Refused), (2, Just In), (3, Just In)]
    it "agrees with the definition written out plainly, before and after a choice" $
        withNumTests 1500 $
            checkCoverage $
                forAllShrink (scenario Everything) smaller \s ->
                    forAll (chooseInt (0, 3)) \which ->
                        let
                            rivals = contested (settled s)
                            choice = Map.mapMaybe (\is -> fst <$> Set.minView (Set.drop (which `mod` Set.size is) is)) rivals
                            e = settledChoosing choice s
                            expected = define choice s
                        in
                            cover 4 (not (Map.null rivals)) "used twice" $
                                (verdictOf <$> judgements e, adoptedHeads e, agreed e)
                                    === (outcomes expected, tops expected, whole expected)
    it "names the same rivals whatever the order" $
        forAllShrink (scenario Everything) smaller \s ->
            forAll (shuffled s) \t -> contested (settled t) === contested (settled s)
    where
        agreed :: Evaluated -> Maybe Balances
        agreed e = case reading e of
            Agreed _ s -> Just s
            Conflicted _ -> Nothing
