-- | 攻撃と、正当な使い方の場面。何が起きるべきかを、一つずつ書き下す。
module ExampleSpec (spec) where

import Data.Set (Set)
import Test.Hspec

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Definition
import Eyrie
import Eyrie.Testing.Bank
import Eyrie.Testing.Scenario
import Support


-- | 端末 A・B（管理できる）、C（記録だけ）、利用者 U。
a, b, c, u :: Principal
a = founder origin
b = deputy origin
c = clerk origin
u = approver origin


bill :: Int -> [Event]
bill n = [Bill n 10]


shouldJudge :: [Recorded] -> [(Int, Verdict)] -> Expectation
shouldJudge ws expected = do
    e <- evaluation <$> receive ws (founding origin)
    [(i, verdictOf <$> judgementOf e (sampleId i)) | (i, _) <- expected]
        `shouldBe` [(i, Just v) | (i, v) <- expected]


-- | 失効した著者の記録を別の著者が裏書きし、その後で自分の登録を失効させる。
witnessed :: [Recorded]
witnessed =
    [ entry 1 origin c (bill 1)
    , entry 2 (sampleId 1) b (bill 2)
    , control 3 origin a (Revoke c)
    , control 4 (sampleId 2) b (Revoke b)
    ]


headsOf :: [Recorded] -> IO (Set CommitId)
headsOf ws = adoptedHeads . evaluation <$> receive ws (founding origin)


answer :: [Recorded] -> IO (Reading Balances Problem)
answer ws = reading . evaluation <$> receive ws (founding origin)


conflicting :: Reading Balances Problem -> Bool
conflicting = \case
    Conflicted _ -> True
    Agreed _ _ -> False


spec :: Spec
spec = do
    describe "FR-EYR-113 失効の境界" do
        it "keeps what the revocation had seen, and drops what was written beside it" $
            [ entry 1 origin c (bill 1)
            , control 2 (sampleId 1) a (Revoke c)
            , entry 3 (sampleId 1) c (bill 3)
            , entry 4 (sampleId 2) c (bill 4)
            ]
                `shouldJudge` [(1, In), (2, In), (3, Beyond), (4, Refused)]
        it "accepts a commit beside the revocation once another author has built on it" $
            [entry 1 origin c (bill 1), entry 2 (sampleId 1) b (bill 2), control 3 origin a (Revoke c)]
                `shouldJudge` [(1, In), (2, In), (3, In)]
        it "FR-EYR-116 does not count a merge as another author's word" $
            [ entry 1 origin c (bill 1)
            , entry 2 origin c (bill 2)
            , mergeOf 3 [1, 2]
            , control 4 origin a (Revoke c)
            ]
                `shouldJudge` [(1, Beyond), (2, Beyond), (3, Beyond), (4, In)]
        it "does not let a revoked device enrol another one to vouch for it" $
            [ entry 1 origin b (bill 1)
            , control 2 (sampleId 1) b (Enrol (Enrolment (Set.singleton Write) Nothing ItsSignature))
            , entry 3 (sampleId 2) (Principal (sampleId 2) 0) (bill 3)
            , control 4 origin a (Revoke b)
            ]
                `shouldJudge` [(1, Beyond), (2, Beyond), (3, Beyond), (4, In)]
        it "keeps a device enrolled before the enroller was revoked" $
            [ control 1 origin b (Enrol (Enrolment (Set.singleton Write) Nothing ItsSignature))
            , control 2 (sampleId 1) a (Revoke b)
            , entry 3 (sampleId 1) (Principal (sampleId 1) 0) (bill 3)
            ]
                `shouldJudge` [(1, In), (2, In), (3, In)]
        it "asks for a commit to precede every revocation, not only one of them" $
            [ entry 1 origin c (bill 1)
            , control 2 (sampleId 1) b (Revoke c)
            , control 3 origin a (Revoke c)
            , control 4 origin a (Revoke b)
            ]
                `shouldJudge` [(1, Beyond), (2, Beyond), (3, In), (4, In)]
        it "FR-EYR-114 lets both take effect when two devices revoke each other" do
            let
                ws = [control 1 origin a (Revoke b), control 2 origin b (Revoke a), entry 3 origin c (bill 3)]
            ws `shouldJudge` [(1, In), (2, In), (3, In)]
            (ws <> [entry 4 (sampleId 1) b (bill 4)]) `shouldJudge` [(4, Refused)]
        it "FR-EYR-114 judges mutual revocations the same whichever arrives first" do
            let
                ws = [control 1 origin a (Revoke b), control 2 origin b (Revoke a)]
                verdicts e = [(i, verdictOf <$> judgementOf e (sampleId i)) | i <- [1, 2]]
            one <- verdicts . evaluation <$> receive ws (founding origin)
            other <- verdicts . evaluation <$> receive (reverse ws) (founding origin)
            oneByOne' <- verdicts <$> oneByOne ws (founding origin)
            oneByOne'' <- verdicts <$> oneByOne (reverse ws) (founding origin)
            one `shouldBe` [(1, Just In), (2, Just In)]
            other `shouldBe` one
            oneByOne' `shouldBe` one
            oneByOne'' `shouldBe` one
        it "FR-EYR-114 keeps mutual revocations inside when a key is handed over with them" $
            [ controls
                1
                origin
                a
                [Revoke b, Entrust (sampleKey 1) (Set.singleton (Enrolled a))]
            , control 2 origin b (Revoke a)
            ]
                `shouldJudge` [(1, In), (2, In)]
        it "FR-EYR-114 does not keep a revocation inside when it also enrols someone" $
            [ controls
                1
                origin
                a
                [ Revoke b
                , Enrol (Enrolment (Set.singleton Write) Nothing ItsSignature)
                ]
            , control 2 origin b (Revoke a)
            ]
                -- 片方が取り上げるだけではないので、互いとはみなさず、どちらも境界で見る
                `shouldJudge` [(1, Beyond), (2, Beyond)]
        it "FR-EYR-114 does not treat a revocation written after seeing the other as mutual" $
            [control 1 origin a (Revoke b), control 2 (sampleId 1) b (Revoke a)]
                `shouldJudge` [(1, In), (2, Refused)]
        it "FR-EYR-114 keeps a withdrawal and a revocation inside when they take from each other" $
            [ control 1 origin a (Withdraw b (Set.singleton Manage))
            , control 2 origin b (Revoke a)
            ]
                `shouldJudge` [(1, In), (2, In)]
        it "FR-EYR-114 keeps mutual withdrawals inside" $
            [ control 1 origin a (Withdraw b (Set.singleton Manage))
            , control 2 origin b (Withdraw a (Set.singleton Manage))
            ]
                `shouldJudge` [(1, In), (2, In)]
        it "FR-EYR-114 does not let a mutual taking lift a commit whose parent is beyond the boundary" $
            [ control 1 origin a (Revoke c)
            , entry 2 origin c (bill 2)
            , control 3 (sampleId 2) a (Revoke b)
            , control 4 origin b (Revoke a)
            ]
                -- 1 も、4 に対しては片側の取り上げなので境界の外に置く
                `shouldJudge` [(1, Beyond), (2, Beyond), (3, Beyond), (4, In)]
        it "FR-EYR-114 does not treat a device enrolled beside the revocation as taking back" $
            [ control 1 origin b (Enrol (Enrolment (Set.fromList [Write, Manage]) Nothing ItsSignature))
            , control 2 (sampleId 1) (Principal (sampleId 1) 0) (Revoke a)
            , control 3 origin a (Revoke b)
            ]
                -- 3 も、2 に対しては片側の取り上げなので境界の外に置く
                `shouldJudge` [(1, Beyond), (2, Beyond), (3, Beyond)]
        it "FR-EYR-114 does not treat the same device enrolled again as another author taking back" $
            [ control 1 origin a (Enrol (Enrolment (Set.fromList [Write, Manage]) (Just a) ItsSignature))
            , control 2 (sampleId 1) a (Revoke (Principal (sampleId 1) 0))
            , control 3 (sampleId 1) (Principal (sampleId 1) 0) (Revoke a)
            ]
                `shouldJudge` [(1, In), (2, Beyond), (3, Beyond)]
        it "lets a device record its own revocation" $
            [control 1 origin b (Revoke b), entry 2 origin b (bill 2)] `shouldJudge` [(1, In), (2, Beyond)]
        it "FR-EYR-114 carries a revocation over to the enrolment that succeeds the revoked one" $
            [ control 1 origin a (Enrol (Enrolment (Set.fromList [Write, Manage]) (Just c) ItsSignature))
            , entry 2 (sampleId 1) (Principal (sampleId 1) 0) (bill 2)
            , control 3 origin b (Revoke c)
            ]
                `shouldJudge` [(1, In), (2, Beyond), (3, In)]
        it "FR-EYR-114 lets a revoked device write again once it is enrolled anew by one that knew" $
            [ control 1 origin a (Revoke c)
            , control 2 (sampleId 1) a (Enrol (Enrolment (Set.singleton Write) (Just c) ItsSignature))
            , entry 3 (sampleId 2) (Principal (sampleId 2) 0) (bill 3)
            ]
                `shouldJudge` [(1, In), (2, In), (3, In)]
        it "FR-EYR-114 still bounds the device enrolled anew by a revocation its enroller did not know of" $
            [ control 1 origin a (Revoke c)
            , control 2 (sampleId 1) a (Enrol (Enrolment (Set.singleton Write) (Just c) ItsSignature))
            , entry 3 (sampleId 2) (Principal (sampleId 2) 0) (bill 3)
            , control 4 origin b (Revoke c)
            ]
                `shouldJudge` [(1, In), (2, In), (3, Beyond), (4, In)]
        it "FR-EYR-116 does not let the device enrolled anew vouch for what it wrote beside its revocation" $
            [ entry 1 origin c (bill 1)
            , control 2 origin a (Revoke c)
            , control 3 (sampleId 2) a (Enrol (Enrolment (Set.singleton Write) (Just c) ItsSignature))
            , mergeOf 4 [1, 3]
            , entry 5 (sampleId 4) (Principal (sampleId 3) 0) (bill 5)
            ]
                `shouldJudge` [(1, Beyond), (2, In), (3, In), (4, Beyond), (5, NoGround)]
        it "FR-EYR-116 keeps an author's word that the author's own revocation had seen" $
            witnessed `shouldJudge` [(1, In), (2, In), (3, In), (4, In)]
        it "FR-EYR-116 drops that word once a revocation that had not seen it arrives" $
            (witnessed <> [control 5 origin a (Revoke b)]) `shouldJudge` [(1, Beyond), (2, Beyond), (4, Beyond)]
        it "leaves a device alone when a revoked one claims to succeed it" $
            [ control 1 origin b (Enrol (Enrolment (Set.singleton Write) (Just c) ItsSignature))
            , entry 2 origin c (bill 2)
            , control 3 origin a (Revoke b)
            ]
                `shouldJudge` [(1, Beyond), (2, In), (3, In)]
        it "does not take the same device enrolled again for another author" $
            [ entry 1 origin c (bill 1)
            , control 2 (sampleId 1) c (Enrol (Enrolment (Set.singleton Write) (Just c) ItsSignature))
            , control 3 origin a (Enrol (Enrolment (Set.singleton Write) (Just c) ItsSignature))
            , control 4 origin a (Withdraw c (Set.singleton Write))
            ]
                `shouldJudge` [(1, Beyond), (2, Refused), (3, In), (4, In)]
    describe "FR-EYR-113 権限の縮小と、頼る利用者" do
        it "bounds only the commits that need the withdrawn permission" $
            [ control 1 origin a (Withdraw b (Set.singleton Manage))
            , control 2 origin b (Revoke c)
            , entry 3 origin b (bill 3)
            ]
                `shouldJudge` [(1, In), (2, Beyond), (3, In)]
        it "applies to an enrolment that succeeded without knowing of the withdrawal" $
            [ control 1 origin a (Withdraw b (Set.singleton Manage))
            , control 2 origin a (Enrol (Enrolment (Set.fromList [Write, Manage]) (Just b) ItsSignature))
            , control 3 (sampleId 2) (Principal (sampleId 2) 0) (Revoke c)
            ]
                `shouldJudge` [(1, In), (2, In), (3, Beyond)]
        it "does not apply to an enrolment granted after the withdrawal" $
            [ control 1 origin a (Withdraw b (Set.singleton Manage))
            , control 2 (sampleId 1) a (Enrol (Enrolment (Set.fromList [Write, Manage]) (Just b) ItsSignature))
            , control 3 (sampleId 2) (Principal (sampleId 2) 0) (Revoke c)
            ]
                `shouldJudge` [(1, In), (2, In), (3, In)]
        it "does not let the same device vouch for its use of a revoked user" do
            let
                approved =
                    Recorded
                        ( Footprint
                            (sampleId 1)
                            (Events origin (signedAs c [(c, [Write]), (u, [Approve])]) {cosigners = Set.singleton u} Map.empty)
                        )
                        (bill 1)
                stop = control 3 origin a (Revoke u)
            [approved, entry 2 (sampleId 1) c (bill 2), stop] `shouldJudge` [(1, Beyond), (2, In)]
            [approved, entry 2 (sampleId 1) b (bill 2), stop] `shouldJudge` [(1, In), (2, In)]
        it
            "does not let another device vouch for the use of a user whose permission was withdrawn, by relying on that user"
            do
                let
                    using i parent device relied =
                        Recorded
                            ( Footprint
                                (sampleId i)
                                ( Events
                                    parent
                                    (signedAs device ((device, [Write]) : relied)) {cosigners = Set.fromList (map fst relied)}
                                    Map.empty
                                )
                            )
                            (bill i)
                    approved = using 1 origin c [(u, [Approve])]
                    lowered = control 3 origin a (Withdraw u (Set.singleton Approve))
                [approved, using 2 (sampleId 1) b [(u, [Approve])], lowered]
                    `shouldJudge` [(1, Beyond), (2, Beyond), (3, In)]
                [approved, using 2 (sampleId 1) b [], lowered] `shouldJudge` [(1, In), (2, In), (3, In)]
        it "refuses a control that the author may not make, with everything it carries" $
            [ control 1 origin c (Enrol (Enrolment (Set.singleton Write) Nothing ItsSignature))
            , entry 2 (sampleId 1) (Principal (sampleId 1) 0) (bill 2)
            , entry 3 (sampleId 1) b (bill 3)
            ]
                `shouldJudge` [(1, Refused), (2, Refused), (3, In)]
        it "FR-EYR-114 lets a revoked device hold nothing" do
            e <- evaluation <$> receive [control 1 origin a (Revoke b)] (founding origin)
            fmap (holds b Manage) (authorityOf e origin) `shouldBe` Just True
            fmap (holds b Manage) (authorityOf e (sampleId 1)) `shouldBe` Just False
    describe "FR-EYR-117 競合" do
        let
            takes i parent amount = entry i parent c [Withdrawal 1 0 amount]
        it "adopts both of two withdrawals that cannot both stand, and reports the pair" do
            let
                ws = [takes 1 origin 60, takes 2 origin 60]
            ws `shouldJudge` [(1, In), (2, In)]
            answer ws >>= \case
                Agreed _ _ -> expectationFailure "the heads were taken to agree"
                Conflicted found -> do
                    [(x, y) | (x, y, _) <- clashing found] `shouldBe` [(sampleId 1, sampleId 2)]
                    parted found
                        `shouldBe` Divergence
                            (Set.singleton origin)
                            (Map.fromList [(sampleId 1, [sampleId 1]), (sampleId 2, [sampleId 2])])
                    fmap (Map.lookup 0 . balances) (branches found)
                        `shouldBe` Map.fromList [(sampleId 1, Just 40), (sampleId 2, Just 40)]
        it "does not depend on which side has the smaller identifier when a balance dips in between" do
            let
                dips [i, j, k] = [takes i origin 60, takes j origin 60, entry k (sampleId j) c [Deposit 1 0 60]]
                dips _ = []
            fmap conflicting (answer (dips [1, 2, 3])) `shouldReturn` True
            fmap conflicting (answer (dips [3, 2, 1])) `shouldReturn` True
        it "reports three withdrawals that clash only together, without a pair" do
            answer [takes 1 origin 40, takes 2 origin 40, takes 3 origin 40] >>= \case
                Agreed _ _ -> expectationFailure "the heads were taken to agree"
                Conflicted found -> clashing found `shouldBe` []
        it "excludes a merge of heads that do not agree, and what follows it" do
            let
                ws = [takes 1 origin 60, takes 2 origin 60, mergeOf 3 [1, 2], entry 4 (sampleId 3) b (bill 4)]
            ws `shouldJudge` [(3, Unjoined), (4, NoGround)]
            headsOf ws `shouldReturn` Set.fromList [sampleId 1, sampleId 2]
        it "conflicts over a value rewritten on both sides, until a commit that knew both" do
            let
                names' n i parent = entry i parent b [Rename 0 n]
                ws = [names' 1 1 origin, names' 2 2 origin]
                named = \case
                    Agreed _ s -> fst <$> Map.lookup 0 (names s)
                    Conflicted _ -> Nothing
            ws `shouldJudge` [(1, In), (2, In)]
            answer ws >>= (`shouldSatisfy` conflicting)
            fmap named (answer [names' 1 1 origin, names' 2 2 (sampleId 1), entry 3 origin c (bill 3)])
                `shouldReturn` Just 2
        it "FR-EYR-103 leaves an excluded commit out of the heads" do
            let
                ws = [takes 1 origin 1000, entry 2 origin b (bill 2)]
            ws `shouldJudge` [(1, Wrong (Overdrawn 0)), (2, In)]
            headsOf ws `shouldReturn` Set.singleton (sampleId 2)
    describe "FR-EYR-053 FR-EYR-115 解決" do
        let
            takes i parent amount = entry i parent c [Withdrawal 1 0 amount]
            apart = [takes 1 origin 60, takes 2 origin 60]
            balance = \case
                Agreed _ s -> Map.lookup 0 (balances s)
                Conflicted _ -> Nothing
        it "takes the chosen side only" do
            let
                ws = apart <> [resolutionOf 3 [1, 2] [1] b]
            ws `shouldJudge` [(1, In), (2, In), (3, In)]
            fmap balance (answer ws) `shouldReturn` Just 40
            fmap (setAside . evaluation) (receive ws (founding origin))
                `shouldReturn` Set.singleton (sampleId 1)
        it "must settle the conflict, and may not leave behind what built on a dropped commit" $
            ( apart
                <> [ entry 3 (sampleId 1) c (bill 3)
                   , resolutionOf 4 [2, 3] [] b
                   , resolutionOf 5 [2, 3] [1] b
                   , resolutionOf 6 [2, 3] [1, 3] b
                   ]
            )
                `shouldJudge` [(4, Unjoined), (5, BadDrops), (6, In)]
        it "FR-EYR-054 agrees when two devices choose alike, and conflicts when they choose differently" do
            fmap balance (answer (apart <> [resolutionOf 3 [1, 2] [1] a, resolutionOf 4 [1, 2] [1] b]))
                `shouldReturn` Just 40
            fmap conflicting (answer (apart <> [resolutionOf 3 [1, 2] [1] a, resolutionOf 4 [1, 2] [2] b]))
                `shouldReturn` True
        it "conflicts with a commit written on a dropped one without knowing of the resolution" do
            let
                ws = apart <> [resolutionOf 3 [1, 2] [1] a, entry 4 (sampleId 1) c (bill 4)]
            answer ws >>= \case
                Agreed _ _ -> expectationFailure "the heads were taken to agree"
                Conflicted found -> clash found `shouldBe` BuiltOnDropped (sampleId 4) (sampleId 3)
            (ws <> [resolutionOf 5 [3, 4] [4] a]) `shouldJudge` [(5, In)]
            fmap conflicting (answer (apart <> [resolutionOf 3 [1, 2] [1] a, entry 4 (sampleId 2) c (bill 4)]))
                `shouldReturn` False
        it "FR-EYR-113 does not let a revoked device start a conflict by writing on a dropped commit" do
            let
                ws =
                    apart
                        <> [resolutionOf 3 [1, 2] [1] a, control 4 (sampleId 3) a (Revoke c), entry 5 (sampleId 1) c (bill 5)]
            ws `shouldJudge` [(5, Beyond)]
            fmap balance (answer ws) `shouldReturn` Just 40
        it "names the adopted commit, not the excluded one below it, as written on a dropped commit" do
            let
                ws =
                    apart <> [resolutionOf 3 [1, 2] [1] a, takes 4 (sampleId 1) 1000, entry 5 (sampleId 4) c (bill 5)]
            ws `shouldJudge` [(4, Wrong (Overdrawn 0)), (5, In)]
            answer ws >>= \case
                Agreed _ _ -> expectationFailure "the heads were taken to agree"
                Conflicted found -> clash found `shouldBe` BuiltOnDropped (sampleId 5) (sampleId 3)
        it "does not blame a resolution for keeping what an earlier one had already dropped" do
            let
                ws =
                    apart
                        <> [ resolutionOf 3 [1, 2] [1] a
                           , resolutionOf 4 [1, 2] [1] b
                           , takes 5 (sampleId 3) 30
                           , takes 6 (sampleId 3) 30
                           , resolutionOf 7 [5, 6] [5] a
                           ]
            fmap balance (answer ws) `shouldReturn` Just 10
        it "lets a later resolution drop an earlier one, whose choice then has no effect" do
            let
                ws =
                    apart
                        <> [ resolutionOf 3 [1, 2] [1] a
                           , resolutionOf 4 [1, 2] [2] b
                           , resolutionOf 5 [3, 4] [2, 4] b
                           ]
            ws `shouldJudge` [(5, BadDrops)]
            let
                chosen = apart <> [resolutionOf 3 [1, 2] [1] a, resolutionOf 4 [1, 2] [2] b, resolutionOf 5 [3, 4] [4] b]
            chosen `shouldJudge` [(5, In)]
            fmap (setAside . evaluation) (receive chosen (founding origin))
                `shouldReturn` Set.fromList (map sampleId [1, 4])
        it "FR-EYR-056 names the same pair, whichever of three differing resolutions arrived first" do
            let
                three = [resolutionOf 3 [1, 2] [1] a, resolutionOf 4 [1, 2] [2] b, resolutionOf 5 [1, 2] [1, 2] a]
                named ws =
                    fmap
                        (\e -> judgementOf (evaluation e) (sampleId 6))
                        (receive (apart <> ws <> [mergeOf 6 [3, 4, 5]]) (founding origin))
            named three `shouldReturn` Just (DoesNotJoin (Disagree (sampleId 3) (sampleId 4)))
            named (reverse three) `shouldReturn` Just (DoesNotJoin (Disagree (sampleId 3) (sampleId 4)))
        it "refuses to drop a commit that is not among its ancestors" $
            (apart <> [resolutionOf 3 [1, 2] [1, 9] b]) `shouldJudge` [(3, BadDrops)]
        it "keeps a revocation in force after the commit that carries it is dropped" do
            let
                ws = [control 1 origin a (Revoke c), entry 2 origin b (bill 2), resolutionOf 3 [1, 2] [1] b]
            ws `shouldJudge` [(1, In), (3, In)]
            (ws <> [entry 4 (sampleId 3) c (bill 4)]) `shouldJudge` [(4, Refused)]
