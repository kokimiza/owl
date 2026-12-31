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
    let
        -- 断られる記録では、わざと全残高を失う予測を作る。次の判定に漏れてはいけない。
        forecast at events prior = Just (either (const (start bankRule)) id (step bankRule at events prior))
        proposed = bank {rule = Predictable (start bankRule) (step bankRule) forecast}
        compareWithSerial s =
            let
                fetch = reads' (bodiesOf (root s : later s))
                initial = settled s {later = []}
                parallelResult = evaluation (runIdentity (advance proposed fetch (map footprint (later s)) initial))
                answer e = (judgements e, adoptedHeads e, setAside e, reading e)
            in
                answer parallelResult === answer (settled s)
    it "NFR-EYR-006 agrees with serial judgement through forks, revocation, exclusions and resolutions"
        $ withNumTests 1500
        $ forAllShrink histories smaller compareWithSerial
    it "NFR-EYR-006 discards speculative successors after a refusal anywhere in a batch" $
        forAll (chooseInt (2, 39)) \bad ->
            let
                one n = entry n (sampleId (n - 1)) (founder origin) [movement n]
                movement n
                    | n == bad = Deposit 1 1 0
                    | n == bad + 1 = Withdrawal 1 1 1
                    | otherwise = Deposit 1 1 2
            in
                compareWithSerial (Scenario (founding origin) (map one [1 .. 40]))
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
        -- 孫も解決も同じ。その主体が登録した主体は、登録そのものが無い
        verdictsOf
            [ hidden
            , control 2 (sampleId 1) smuggled device
            , entry 3 (sampleId 2) (Principal (sampleId 2) 0) [Deposit 1 1 5]
            , entry 4 (sampleId 1) (founder origin) [Deposit 1 1 5]
            , entry 5 (sampleId 1) (deputy origin) [Deposit 1 1 5]
            , resolutionOf 6 [4, 5] [] smuggled
            ]
            `shouldReturn` [Wrong NotPositive, Rootless, Refused, In, In, Rootless]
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
    describe "FR-EYR-146 a principal enrolled by a commit that the rule refused" do
        let
            smuggled = Principal (sampleId 1) 0
            a = founder origin
            c = clerk origin
            hidden more =
                refusedByRule
                    (sampleId 1)
                    ((0, Enrol (Enrolment (Set.fromList [Write, Manage]) Nothing ItsSignature)) : more)
            verdictsOf ws = do
                now <- evaluation <$> receive ws (founding origin)
                pure [(i, verdictOf <$> judgementOf now (sampleId i)) | i <- [1 .. length ws]]
            -- 一度に届いても、一つずつ届いても同じ
            eitherWay ws = do
                one <- verdictsOf ws
                e <- oneByOne ws (founding origin)
                [(i, verdictOf <$> judgementOf e (sampleId i)) | i <- [1 .. length ws]] `shouldBe` one
                pure one
        it "cannot revoke anyone, while the refused commit itself still can" do
            eitherWay
                [hidden [], control 2 (sampleId 1) smuggled (Revoke c), entry 3 (sampleId 2) c [Deposit 1 1 5]]
                `shouldReturn` [(1, Just (Wrong NotPositive)), (2, Just Rootless), (3, Just In)]
            eitherWay [hidden [(1, Revoke c)], entry 2 (sampleId 1) c [Deposit 1 1 5]]
                `shouldReturn` [(1, Just (Wrong NotPositive)), (2, Just Refused)]
        it "cannot vouch for what a revoked device wrote as if before its revocation" $
            eitherWay
                [ hidden []
                , control 2 (sampleId 1) a (Revoke c)
                , entry 3 (sampleId 1) c [Deposit 1 1 5]
                , entry 4 (sampleId 3) smuggled [Deposit 1 1 5]
                ]
                `shouldReturn` [(1, Just (Wrong NotPositive)), (2, Just In), (3, Just Beyond), (4, Just Rootless)]
        it "cannot do either through those that it enrols in turn" $
            eitherWay
                [ hidden []
                , control
                    2
                    (sampleId 1)
                    smuggled
                    (Enrol (Enrolment (Set.fromList [Write, Manage]) Nothing ItsSignature))
                , control 3 (sampleId 2) (Principal (sampleId 2) 0) (Revoke c)
                , entry 4 (sampleId 3) c [Deposit 1 1 5]
                ]
                `shouldReturn` [(1, Just (Wrong NotPositive)), (2, Just Rootless), (3, Just Refused), (4, Just In)]
        it "cannot do either through one that a member enrolled as its successor" $
            eitherWay
                [ hidden []
                , control
                    2
                    (sampleId 1)
                    a
                    (Enrol (Enrolment (Set.fromList [Write, Manage]) (Just smuggled) ItsSignature))
                , control 3 (sampleId 2) (Principal (sampleId 2) 0) (Revoke c)
                , entry 4 (sampleId 3) c [Deposit 1 1 5]
                ]
                `shouldReturn` [(1, Just (Wrong NotPositive)), (2, Just Rootless), (3, Just Rootless), (4, Just In)]
        it "is not made so by a thief, who would undo the revocation by whom it enrolled" $
            -- 3 の deputy は、自分を失効させる 4 を消すために、2 の著者を縮小する。2 は、著者が自分で書いた 1 の残高に頼っている
            eitherWay
                [ entry 1 origin a [Deposit 1 1 5]
                , Recorded
                    ( Footprint
                        (sampleId 2)
                        ( Events
                            (sampleId 1)
                            (signedAs a [(a, [Manage])])
                            (Map.singleton 0 (Enrol (Enrolment (Set.fromList [Write, Manage]) (Just a) ItsSignature)))
                        )
                    )
                    [Withdrawal 1 1 5]
                , control 3 origin (deputy origin) (Withdraw a (Set.fromList [Write]))
                , control 4 (sampleId 2) (Principal (sampleId 2) 0) (Revoke (deputy origin))
                , entry 5 (sampleId 3) (deputy origin) [Deposit 1 1 5]
                ]
                `shouldReturn` [ (1, Just Beyond)
                               , (2, Just (Wrong (Overdrawn 1)))
                               , (3, Just Beyond)
                               , (4, Just Rootless)
                               , (5, Just Beyond)
                               ]
        it "is judged by all its ancestors, however much came between" $ do
            -- 1 は 2 で境界の外になる。8 は 1 の残高に頼るので断られるが、書かれた時点では正しいので、9 の失効は効く
            let
                manages i parent more = Footprint (sampleId i) (Events (sampleId parent) (signedAs a [(a, [Manage])]) more)
                b = deputy origin
                device = Enrolment (Set.fromList [Write, Manage]) (Just a) ItsSignature
            verdicts' <-
                eitherWay $
                    [ entry 1 origin a [Deposit 1 1 5]
                    , control 2 origin b (Withdraw a (Set.fromList [Write]))
                    , Recorded (manages 3 1 Map.empty) []
                    ]
                        <> [entry n (sampleId (if n == 4 then 2 else n - 1)) b [Deposit 1 2 1] | n <- [4 .. 7]]
                        <> [ Recorded (manages 8 3 (Map.singleton 0 (Enrol device))) [Withdrawal 1 1 5]
                           , control 9 (sampleId 8) (Principal (sampleId 8) 0) (Revoke c)
                           , entry 10 (sampleId 9) c [Deposit 1 1 5]
                           ]
            [v | v@(n, _) <- verdicts', n `elem` [1, 3, 8, 9, 10]]
                `shouldBe` [ (1, Just Beyond)
                           , (3, Just In)
                           , (8, Just (Wrong (Overdrawn 1)))
                           , (9, Just Rootless)
                           , (10, Just Refused)
                           ]
        it "stays without power, and is not shown as active, even if the commit comes to be adopted" $ do
            -- 1 の締めが境界の外になると、2 は通る。書かれた時点では断られたので、登録は使えないまま
            let
                enrolled' = Principal (sampleId 2) 0
                device = Enrolment (Set.fromList [Write]) (Just a) ItsSignature
                ws =
                    [ entry 1 origin a [Close 1 0]
                    , Recorded
                        ( Footprint
                            (sampleId 2)
                            (Events (sampleId 1) (signedAs a [(a, [Manage])]) (Map.singleton 0 (Enrol device)))
                        )
                        [Deposit 1 1 5]
                    , control 3 origin (deputy origin) (Withdraw a (Set.fromList [Write]))
                    , entry 4 (sampleId 2) enrolled' [Deposit 2 1 5]
                    ]
            eitherWay ws `shouldReturn` [(1, Just Beyond), (2, Just In), (3, Just In), (4, Just Rootless)]
            now <- evaluation <$> receive ws (founding origin)
            after' <- maybe (fail "no authority") pure (authorityOf now (sampleId 2))
            Map.member enrolled' (activePrincipals after') `shouldBe` False
            Map.member enrolled' (lingeringPrincipals after') `shouldBe` True
        it "does not keep out one whose enrolment was refused only because of what it did" $
            -- 4 は 1 で登録された主体の縮小。効いている間だけ、2 が境界の外になり、残高が足りずに 3 も断られる
            eitherWay
                [ hidden []
                , entry 2 origin a [Deposit 1 1 5]
                , Recorded
                    ( Footprint
                        (sampleId 3)
                        ( Events
                            (sampleId 2)
                            (signedAs a [(a, [Manage])])
                            (Map.singleton 0 (Enrol (Enrolment (Set.fromList [Write]) (Just a) ItsSignature)))
                        )
                    )
                    [Withdrawal 1 1 5]
                , control 4 (sampleId 1) smuggled (Withdraw a (Set.fromList [Write]))
                , entry 5 (sampleId 3) (Principal (sampleId 3) 0) [Deposit 1 1 5]
                ]
                `shouldReturn` [ (1, Just (Wrong NotPositive))
                               , (2, Just In)
                               , (3, Just In)
                               , (4, Just Rootless)
                               , (5, Just In)
                               ]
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
