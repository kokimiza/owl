module JudgeSpec (spec) where

import Data.Functor.Identity (runIdentity)
import Data.List (sort)
import Data.Maybe (fromMaybe)
import Test.Hspec
import Test.QuickCheck

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Definition
import Eyrie
import Eyrie.Testing.Bank
import Eyrie.Testing.Scenario
import Support


spec :: Spec
spec = describe "EI-3 採否と状態" do
    it "NFR-EYR-011 draws forks, exclusions and conflicts often enough to test with" $
        checkCoverage $
            forAllShrink histories smaller \s ->
                let
                    e = settled s
                    verdicts = map verdictOf (Map.elems (judgements e))
                    seen v = v `elem` verdicts
                in
                    cover 5 (seen Refused) "refused by authority"
                        $ cover 15 (seen Beyond) "beyond a boundary"
                        $ cover 20 (any wrong verdicts) "against the rule"
                        $ cover 3 (seen Unjoined) "joins heads that do not agree"
                        $ cover 2 (seen BadDrops) "drops the wrong commits"
                        $ cover 5 (seen NoGround) "without ground"
                        $ cover 1 (seen Rootless) "enrolled by a refused commit"
                        $ cover 5 (not (Set.null (setAside e))) "dropped by a resolution"
                        $ cover 15 (conflicted e) "in conflict"
                        $ cover 30 (not (conflicted e)) "agreed"
                        $ cover 40 (Set.size (adoptedHeads e) > 1) "forked"
                        $ property True
    it "FR-EYR-113 agrees with the definition written out plainly" $
        withNumTests 3000 $
            forAllShrink histories smaller \s ->
                let
                    expected = define Map.empty s
                    e = settled s
                in
                    (verdictOf <$> judgements e, adoptedHeads e, agreed e)
                        === (outcomes expected, tops expected, whole expected)
    it "FR-EYR-056 FR-EYR-047 reaches the same answer whatever the order and the size of the batches" $
        withNumTests 1000 $
            forAllShrink histories smaller \s ->
                forAll (shuffled s) \t ->
                    forAll (listOf (chooseInt (1, 4))) \sizes ->
                        let
                            one = settled s
                            other =
                                foldl' (\e ws -> evaluation (continued t ws e)) (settled t {later = []}) (batches sizes (later t))
                        in
                            -- 競合の材料も、並びまで同じでなければならない
                            (judgements other, adoptedHeads other, reading other)
                                === (judgements one, adoptedHeads one, reading one)
    it "FR-EYR-144 refuses whoever was enrolled only by a commit that the rule refused" do
        let
            smuggled = Principal (sampleId 1) 0
            device = Enrol (Enrolment (Set.fromList [Write, Manage]) Nothing ItsSignature)
            hidden = refusedByRule (sampleId 1) [(0, device), (1, Revoke (clerk origin))]
            e who ws = evaluation <$> receive ws who
            verdictsOf ws = do
                now <- e (founding origin) ws
                pure (map verdictOf (Map.elems (Map.delete origin (judgements now))))
            writes i parent = entry i parent smuggled [Deposit 1 1 5]
        verdictsOf [hidden, writes 2 (sampleId 1)] `shouldReturn` [Wrong NotPositive, Rootless]
        -- 孫も、その主体が登録した主体も、解決も同じ
        verdictsOf
            [ hidden
            , control 2 (sampleId 1) smuggled device
            , entry 3 (sampleId 2) (Principal (sampleId 2) 0) [Deposit 1 1 5]
            , entry 4 (sampleId 1) (founder origin) [Deposit 1 1 5]
            , entry 5 (sampleId 1) (deputy origin) [Deposit 1 1 5]
            , resolutionOf 6 [4, 5] [] smuggled
            ]
            `shouldReturn` [Wrong NotPositive, Rootless, Rootless, In, In, Rootless]
        -- 登録と違い、失効は効き続ける。断られたことを、取り消しの道具にさせない
        verdictsOf [hidden, entry 2 (sampleId 1) (clerk origin) [Deposit 1 1 5]]
            `shouldReturn` [Wrong NotPositive, Refused]
        -- 断られた記録の上でも、前からいる者は書ける
        verdictsOf [hidden, entry 2 (sampleId 1) (founder origin) [Deposit 1 1 5]]
            `shouldReturn` [Wrong NotPositive, In]
    it "FR-EYR-144 shows a principal enrolled by a refused commit as lingering, not as active" do
        let
            smuggled = Principal (sampleId 1) 0
            hidden =
                refusedByRule
                    (sampleId 1)
                    [(0, Enrol (Enrolment (Set.fromList [Write, Manage]) Nothing ItsSignature))]
            shown i ws = do
                now <- evaluation <$> receive ws (founding origin)
                pure
                    [ ( Map.member smuggled (activePrincipals at)
                      , Map.member smuggled (lingeringPrincipals at)
                      , isActive smuggled at
                      )
                    | Just at <- [authorityOf now (sampleId i)]
                    ]
        shown 1 [hidden] `shouldReturn` [(False, True, False)]
        -- 失効させれば、どちらからも消える。失効は、採用されていない登録も対象にできる
        shown 2 [hidden, control 2 (sampleId 1) (founder origin) (Revoke smuggled)]
            `shouldReturn` [(False, False, False)]
    it "FR-EYR-144 does not let a refused enrolment be succeeded" do
        let
            device = Enrolment (Set.fromList [Write]) Nothing ItsSignature
            hidden = refusedByRule (sampleId 1) [(0, Enrol device)]
        e <-
            evaluation
                <$> receive
                    [ hidden
                    , control 2 (sampleId 1) (founder origin) (Enrol device {succeeds = Just (Principal (sampleId 1) 0)})
                    ]
                    (founding origin)
        (verdictOf <$> judgementOf e (sampleId 2)) `shouldBe` Just Rootless
    it
        "FR-EYR-113 gives the rule the authority at the parents, even of a branch that a resolution dropped"
        $ checkCoverage
        $ withNumTests 1000
        $ forAllShrink histories smaller \s ->
            let
                noting = Rule Map.empty \at _ seen -> Right (Map.insert (self at) (authority at) seen)
                rules = bank {rule = noting} :: Rules Permission [Event] (Map.Map CommitId (Authority Permission)) ()
                fetch = reads' (bodiesOf (root s : later s))
                started = either (error . show) id (runIdentity (evaluate rules fetch (footprint (root s))))
                e = evaluation (runIdentity (advance rules fetch (map footprint (later s)) started))
                parentsIn = Map.fromList [(identity f, parentsOf (lineage f)) | f <- map footprint (root s : later s)]
                expected i = foldMap (foldMap (fromMaybe mempty . authorityOf e)) (Map.lookup i parentsIn)
                noted = case reading e of
                    Agreed _ seen -> seen
                    Conflicted c -> Map.unions (branches c)
            in
                cover 5 (not (Set.null (setAside e))) "dropped by a resolution"
                    $ cover 60 (Map.size noted > 2) "several commits"
                    $ noted === Map.mapWithKey (\i _ -> expected i) noted
    it "FR-EYR-055 reports exactly the judgements that a batch changed" $
        checkCoverage $
            forAllShrink histories smaller \s ->
                forAll (shuffled s) \t ->
                    let
                        (firsts, rest) = splitAt (length (later t) * 2 `div` 3) (later t)
                        earlier = settled t {later = firsts}
                        progress = continued t rest earlier
                        latest = judgements (evaluation progress)
                        expected = Map.filter (uncurry (/=)) (Map.intersectionWith (,) (judgements earlier) latest)
                    in
                        cover 5 (not (Map.null expected)) "some changed" $
                            fmap (\x -> (was x, became x)) (changes progress) === expected
    it "FR-EYR-117 does not let the choice of identifiers decide a judgement" $
        checkCoverage $
            forAllShrink (scenario OnlyLasting) smaller \s ->
                forAll (shuffle (Map.keys (judgements (settled s)))) \ids ->
                    let
                        renaming = Map.fromList (zip (sort ids) ids)
                        into i = Map.findWithDefault i i renaming
                        e = settled s
                        e' = settled (renamed into s)
                    in
                        cover 10 (conflicted e) "in conflict"
                            $ cover 10 (Set.size (adoptedHeads e) > 1 && not (conflicted e)) "forked and agreed"
                            $ (verdictOf <$> judgements e', agreed e')
                                === (Map.mapKeys into (verdictOf <$> judgements e), signedInto into <$> agreed e)
    it "FR-EYR-117 excludes no commit for a change it could not have known of" $
        checkCoverage $
            forAllShrink histories smaller \s ->
                let
                    e = settled s
                    unknown = \case
                        Violates (RenamedBy _) -> True
                        _ -> False
                in
                    cover 1 (clashOf e) "in conflict over a name" $
                        filter unknown (Map.elems (judgements e)) === []
    where
        clashOf e = case reading e of
            Conflicted Conflict {clash = Refuses _ _ (RenamedBy _)} -> True
            _ -> False
        signedInto into s = s {names = fmap (fmap into) (names s)}
        histories = scenario Everything
        wrong = \case
            Wrong _ -> True
            _ -> False
        conflicted e = agreed e == Nothing
        agreed :: Evaluated -> Maybe Balances
        agreed e = case reading e of
            Agreed _ s -> Just s
            Conflicted _ -> Nothing
        batches _ [] = []
        batches (n : ns) ws = let (now, rest) = splitAt n ws in now : batches ns rest
        batches [] ws = [ws]
