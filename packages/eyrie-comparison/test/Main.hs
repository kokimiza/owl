module Main (main) where

import System.IO (hSetEncoding, stderr, stdout, utf8)
import Test.Hspec
import Test.Hspec.QuickCheck (modifyMaxSuccess)
import Test.QuickCheck

import Data.Map.Strict qualified as Map
import Domain.Actor.Registry qualified as Actor
import Domain.Membership qualified as Device

import Differences
import Story
import Telling

import RefusedSpec qualified
import StepSpec qualified
import ThreatSpec qualified
import VeilingSpec qualified


-- Windows のコンソール既定の文字コードに依存せず、日本語のテスト名を出力する
main :: IO ()
main = do
    hSetEncoding stdout utf8
    hSetEncoding stderr utf8
    hspec . parallel . modifyMaxSuccess (const 2000) $ do
        StepSpec.spec
        VeilingSpec.spec
        ThreatSpec.spec
        RefusedSpec.spec
        comparison


comparison :: Spec
comparison =
    describe "OWL と eyrie の採否の比較" do
        it "FR-EYR-114 FR-EYR-116 every difference has a known reason" $
            checkCoverage $ forAllShrinkShow stories fewer shown \ds ->
                let
                    c = compared ds
                    found = [(d, reasons c d) | d <- roots c]
                    refused taken = not (all taken (Map.elems (verdictOf c)))
                in
                    cover 20 (null found && refused owlTakes) "both refuse something, and the same things"
                        $ cover 10 (not (null found)) "they differ"
                        $ tabulate "reason" (concatMap (map show . snd) found)
                        $ counterexample (unlines [show d <> " has no reason" | (d, []) <- found])
                        $ all (not . null . snd) found
        it "FR-EYR-116 both keep the word of a witness that stops the key it was approved with" $
            let
                key = ApprovedWith 0 5
                c =
                    compared
                        [ Deed 0 [] 0 Nameless Found
                        , Deed 1 [0] 0 Nameless (AddDevice 3 Device.Owner)
                        , Deed 2 [1] 0 Nameless (Register 0 Actor.Owner)
                        , Deed 3 [2] 0 Nameless (AddKey 0 5)
                        , Deed 4 [3] 0 key Enter
                        , Deed 5 [4] 3 key (RevokeKey 0 5)
                        , Deed 6 [3] 3 Nameless (ChangeRole 0 Device.Viewer)
                        ]
            in
                ( map number (roots c)
                , map (maybe False eyrieTakes . (`Map.lookup` verdictOf c) . number) (story (told c))
                )
                    `shouldBe` ([], replicate 7 True)
        it
            "FR-EYR-116 OWL alone loses the word of a recovery, and only when it refuses the key the recovery enrols"
            $ do
                let
                    -- 端末 0 が自分を失効させたことを知らない枝で、復旧コードを使った記録が、端末 0 の記録の上に載る
                    differing role reset =
                        [ (number d, reasons c d)
                        | d <- roots c
                        , number d == 5
                        ]
                        where
                            c =
                                compared
                                    [ Deed 0 [] 0 Nameless Found
                                    , Deed 1 [0] 0 Nameless Enter
                                    , Deed 2 [1] 0 Nameless (AddDevice 2 Device.Owner)
                                    , Deed 3 [2] 0 Nameless (RevokeDevice 0)
                                    , Deed 5 [0] 0 Nameless (Register 2 role)
                                    , Deed 7 [5] 3 Nameless (Recover 3 reset)
                                    ]
                differing Actor.Member (Just (2, 7)) `shouldBe` [(5, [TheCodeEnrolsAFirstKey])]
                differing Actor.Member Nothing `shouldBe` []
                differing Actor.Owner (Just (2, 7)) `shouldBe` []

        it "FR-EYR-116 takes nothing from a revoked device that nobody else has built on" $
            checkCoverage $ forAllShrinkShow stories fewer shown \ds ->
                let
                    c = compared ds
                    suspect = unvouched c
                in
                    cover 10 (not (null suspect)) "a revoked device wrote beside its revocation" $
                        [ (d, r)
                        | (d, r) <- suspect
                        , -- 互いに取り上げ合う記録は、どちらも境界の内側に置く（MB7）
                        not
                            ( case act d of
                                ChangeRole _ _ -> True
                                RevokeDevice _ -> True
                                _ -> False
                            )
                        , any eyrieTakes (Map.lookup (number d) (verdictOf c))
                        ]
                            === []

        it "DEC-043 OWL takes nothing from a device whose revocation it has taken, either" $
            checkCoverage $ forAllShrinkShow stories fewer shown \ds ->
                let
                    c = compared ds
                    -- 権限を取り上げるだけの記録は、境界の外でも効く（6.22.2）
                    onlyLowers d = case act d of
                        ChangeRole _ _ -> True
                        RevokeDevice _ -> True
                        _ -> False
                    suspect = [p | p@(d, _) <- unvouchedInOwl c, not (onlyLowers d)]
                    heeded = [r | (_, r) <- unvouched c, any owlTakes (Map.lookup (number r) (verdictOf c))]
                in
                    cover 10 (not (null heeded)) "OWL took a revocation that did not know of a record" $ suspect === []


shown :: Story -> String
shown ds = unlines [show d <> "\n    " <> maybe "-" show (Map.lookup (number d) (verdictOf c)) | d <- ds]
    where
        c = compared ds
