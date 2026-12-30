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
                        , -- 並行して互いに取り上げ合う記録だけは、どちらも境界の内側に置く（MB7）。
                        -- 片側だけの失効や第三者への失効は、比較の対象に残す
                        not (mutualTakings c d r)
                        , any eyrieTakes (Map.lookup (number d) (verdictOf c))
                        ]
                            === []

        it "DEC-043 OWL takes nothing from a device whose revocation it has taken, either" $
            checkCoverage $ forAllShrinkShow stories fewer shown \ds ->
                let
                    c = compared ds
                    -- 権限を取り上げるだけの記録は、境界の外でも効く（6.22.2）。
                    -- 上げる役割変更は取り上げではないので、対象に残す
                    suspect = [p | p@(d, _) <- unvouchedInOwl c, not (takingOnlyDeed c d)]
                    heeded = [r | (_, r) <- unvouched c, any owlTakes (Map.lookup (number r) (verdictOf c))]
                in
                    cover 10 (not (null heeded)) "OWL took a revocation that did not know of a record" $ suspect === []

        describe "FR-EYR-116 互いに取り上げ合うかの判定" do
            let
                -- 端末 0 と 1（どちらも Owner）と、記録だけの端末 2
                base =
                    [ Deed 0 [] 0 Nameless Found
                    , Deed 1 [0] 0 Nameless (AddDevice 1 Device.Owner)
                    , Deed 2 [1] 0 Nameless (AddDevice 2 Device.Bookkeeper)
                    ]
                -- 述語と、eyrie がその記録を受け入れるかを、組で見る
                judge ds d r =
                    let
                        c = compared ds
                        find n = case [e | e <- story (told c), number e == n] of
                            e : _ -> e
                            [] -> Deed n [] 0 Nameless Enter
                    in
                        ( mutualTakings c (find d) (find r)
                        , any eyrieTakes (Map.lookup d (verdictOf c))
                        , any eyrieTakes (Map.lookup r (verdictOf c))
                        )
            it "片側だけが失効させたら、互いとはみなさず、失効を知らない記録は受け入れない" $
                judge (base <> [Deed 3 [2] 1 Nameless Enter, Deed 4 [2] 0 Nameless (RevokeDevice 1)]) 3 4
                    `shouldBe` (False, False, True)
            it "失効される端末が第三者を失効させても、互いとはみなさない" $
                judge (base <> [Deed 3 [2] 1 Nameless (RevokeDevice 2), Deed 4 [2] 0 Nameless (RevokeDevice 1)]) 3 4
                    `shouldBe` (False, False, True)
            it "並行して互いに失効させたら、どちらも受け入れる" $
                judge (base <> [Deed 3 [2] 1 Nameless (RevokeDevice 0), Deed 4 [2] 0 Nameless (RevokeDevice 1)]) 3 4
                    `shouldBe` (True, True, True)
            it "相互の取り上げと並行した復旧鍵による失効は効く" $
                judge
                    ( base
                        <> [ Deed 3 [2] 1 Nameless (ChangeRole 0 Device.Bookkeeper)
                           , Deed 4 [2] 0 Nameless (RevokeDevice 1)
                           , Deed 5 [3] 1 Nameless (Recover 1 Nothing)
                           ]
                    )
                    4
                    5
                    `shouldBe` (False, False, True)
            it "失効を知った後で失効し返しても、互いとはみなさない" $
                judge (base <> [Deed 4 [2] 0 Nameless (RevokeDevice 1), Deed 3 [4] 1 Nameless (RevokeDevice 0)]) 3 4
                    `shouldBe` (False, False, True)
            it "並行して互いの役割を下げたら、どちらも受け入れる" $
                judge
                    ( base
                        <> [ Deed 3 [2] 1 Nameless (ChangeRole 0 Device.Viewer)
                           , Deed 4 [2] 0 Nameless (ChangeRole 1 Device.Viewer)
                           ]
                    )
                    3
                    4
                    `shouldBe` (True, True, True)
            it "役割を上げる変更は、取り上げではない" $
                judge
                    (base <> [Deed 3 [2] 1 Nameless (ChangeRole 2 Device.Owner), Deed 4 [2] 0 Nameless (RevokeDevice 1)])
                    3
                    4
                    `shouldBe` (False, False, True)
            it "並行する操作の後に登録された端末の失効は、互いとはみなさない" $
                judge
                    ( base
                        <> [ Deed 3 [2] 1 Nameless (AddDevice 3 Device.Owner)
                           , Deed 5 [3] 3 Nameless (RevokeDevice 0)
                           , Deed 4 [2] 0 Nameless (RevokeDevice 1)
                           ]
                    )
                    5
                    4
                    -- 4 も 5 に対しては片側の取り上げなので、どちらも境界の外に置く
                    `shouldBe` (False, False, False)
            it "同じ端末同士では、互いとはみなさない" $
                judge (base <> [Deed 3 [2] 1 Nameless (RevokeDevice 1), Deed 4 [2] 1 Nameless (RevokeDevice 1)]) 3 4
                    `shouldBe` (False, False, False)


shown :: Story -> String
shown ds = unlines [show d <> "\n    " <> maybe "-" show (Map.lookup (number d) (verdictOf c)) | d <- ds]
    where
        c = compared ds
