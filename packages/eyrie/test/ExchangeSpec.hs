module ExchangeSpec (spec) where

import Data.Set (Set)
import Test.Hspec
import Test.QuickCheck

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Eyrie
import Eyrie.Exchange
import Eyrie.Judge
import Eyrie.Testing.Bank
import Eyrie.Testing.Scenario
import Support


-- | 一つの履歴から、親について閉じた二つの部分を作る。
twoSides :: Gen (Scenario, Scenario, Scenario)
twoSides = do
    s <- scenario Everything
    let
        some' = do
            wanted <- sublistOf (later s)
            pure s {later = filter (`elem'` closed wanted) (later s)}
        elem' w ids = Set.member (identity (footprint w)) ids
        closed = foldMap (\w -> upTo (identity (footprint w)))
        parents = Map.fromList [(identity (footprint w), parentsOf (lineage (footprint w))) | w <- later s]
        upTo i = Set.insert i (foldMap upTo (Map.findWithDefault [] i parents))
    a <- some' >>= shuffled
    b <- some' >>= shuffled
    pure (s, a, b)


members :: Scenario -> Set CommitId
members s = Set.fromList (map (identity . footprint) (root s : later s))


among :: Scenario -> [CommitId] -> [Recorded]
among s ids = [w | i <- ids, w <- later s, identity (footprint w) == i]


spec :: Spec
spec = describe "端末の間のやり取り" do
    it "FR-EYR-044 列挙したものを渡すと、相手の履歴が両方の和になる。渡す順は、親が先" $
        checkCoverage $ forAll twoSides \(s, a, b) ->
            let
                (mine, theirs) = (settled a, settled b)
                sent = missing (history mine) (landmarks (history theirs))
                after' = continued s (among s sent) theirs
                surplus = Set.intersection (Set.fromList sent) (members b)
            in
                cover 30 (not (null sent)) "足りないものがある"
                    $ cover 10 (not (Set.null surplus)) "相手が持つものも混ざる"
                    $ cover 30 (not (Set.isSubsetOf (members b) (members a))) "相手だけが持つものがある"
                    $ conjoin
                        [ refusedEntry after' === Map.empty
                        , property (identity (footprint (root s)) `notElem` sent)
                        , Set.fromList (map fst (Map.toList (judgements (evaluation after'))))
                            === Set.union (members a) (members b)
                        , property (Set.isSubsetOf (Set.difference (members a) (members b)) (Set.fromList sent))
                        ]

    it "FR-EYR-044 同じ履歴なら、何も送らない" $
        forAll (scenario Everything) \s ->
            forAll (shuffled s) \t ->
                missing (history (settled s)) (landmarks (history (settled t))) === []

    it "FR-EYR-044 共通の祖先が分からなければ、すべてを送る" $
        forAll (scenario Everything) \s ->
            Set.fromList (missing (history (settled s)) Set.empty) === members s

    it "FR-EYR-123 捨ててよいものを捨てても、残りの採否・先端・状態は変わらない" $
        checkCoverage $
            withNumTests 5000 $ forAllShrink (scenario Everything) smaller \s ->
                let
                    whole = settled s
                    loose = spare whole
                    rest = settled s {later = filter ((`Set.notMember` loose) . identity . footprint) (later s)}
                in
                    cover 10 (not (Set.null loose)) "捨ててよいものがある" $
                        conjoin
                            [ judgements rest === Map.withoutKeys (judgements whole) loose
                            , adoptedHeads rest === adoptedHeads whole
                            , reading rest === reading whole
                            , contested rest === contested whole
                            ]

    it "FR-EYR-123 捨てるのは、採用されず、支配イベントを持たないものだけ" $
        forAll (scenario Everything) \s ->
            let
                whole = settled s
                loose = spare whole
            in
                conjoin
                    [ counterexample (show (footprint w)) $
                        maybe False (not . isAdopted) (judgementOf whole (identity (footprint w)))
                            && null (controlsOf (lineage (footprint w)))
                    | w <- later s
                    , Set.member (identity (footprint w)) loose
                    ]

    it "FR-EYR-123 失効した端末は、署名の要らない統合を挟んでも、上限を逃れられない" do
        let
            thief = deputy origin
            flood = [entry n origin thief [Deposit 0 0 1] | n <- [2, 3]]
        e <-
            evaluation
                <$> receive
                    (control 1 origin (founder origin) (Revoke thief) : flood <> [mergeOf 4 [2, 3]])
                    (founding origin)
        spare e `shouldBe` Set.fromList (map sampleId [2, 3, 4])
        attributed e (sampleId 4) `shouldBe` Just thief
        sparedFrom (Set.singleton thief) e `shouldBe` spare e

    it "FR-EYR-123 一台の大量の記録で、ほかの端末の少しの記録を押し出さない" do
        let
            revoking = control 1 origin (founder origin) (Revoke (deputy origin))
            also = control 2 (sampleId 1) (founder origin) (Revoke (clerk origin))
            few = entry 3 origin (clerk origin) [Deposit 0 0 1]
            many = [entry n origin (deputy origin) [Deposit 0 0 1] | n <- [4 .. 9]]
        e <- evaluation <$> receive (revoking : also : few : many) (founding origin)
        Set.size (spare e) `shouldBe` 7
        overflow (const 1) 3 e `shouldBe` Set.fromList (map sampleId [6 .. 9])
        sparedFrom (Set.singleton (clerk origin)) e `shouldBe` Set.singleton (sampleId 3)
        sparedFrom (Set.singleton (deputy origin)) e `shouldBe` Set.fromList (map sampleId [4 .. 9])

    it "FR-EYR-123 上限を超える分だけを、残りが閉じているように選ぶ" $
        checkCoverage $ forAllShrink ((,) <$> scenario Everything <*> chooseInt (0, 6)) (\(s, n) -> (,n) <$> smaller s) \(s, allowance) ->
            let
                whole = settled s
                loose = spare whole
                gone = overflow (const 1) allowance whole
                left = settled s {later = filter ((`Set.notMember` gone) . identity . footprint) (later s)}
            in
                cover 2 (not (Set.null gone) && gone /= loose) "一部だけを捨てる" $
                    conjoin
                        [ property (Set.isSubsetOf gone loose)
                        , property (Set.size (Set.difference loose gone) <= allowance)
                        , property (Set.size loose > allowance || Set.null gone)
                        , judgements left === Map.withoutKeys (judgements whole) gone
                        ]
