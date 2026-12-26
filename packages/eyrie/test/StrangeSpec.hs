-- | 利用側が知らない型のコミット（設計書 5.4、FR-EYR-020）。
module StrangeSpec (spec) where

import Data.List.NonEmpty (NonEmpty (..))
import Test.Hspec

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Eyrie
import Eyrie.Testing.Bank
import Eyrie.Testing.Disk
import Eyrie.Testing.Passbook
import Passbooks
import Placing


spec :: Spec
spec = describe "知らない型のコミット" do
    it "FR-EYR-020 FR-EYR-101 権限のある者が書いたなら、除いた範囲だけを読み、書かずに断る" do
        (r, disk) <- onDisk emptyDisk \store -> founded store >>= deposits 1
        (one, later) <- placing "deputy" (numbered 71 (following disk (rootOf r) (rootOf r) 1 unheard)) disk
        [() | NotUnderstood _ (Unknown "tomorrow" _) <- troubles one] `shouldBe` [()]
        answers one `shouldBe` answers r
        attempt <- says one (banking (Deposit 0 0 1) :| [])
        fmap (const ()) attempt `shouldBe` Left Unsound
        -- その子孫も、使わない
        (two, _) <-
            placing
                "founder"
                (numbered 72 (following later (rootOf r) (strangeIn one) 0 (banking (Deposit 0 0 1))))
                later
        [missing | Orphaned _ missing <- troubles two] `shouldBe` [Set.singleton (strangeIn one)]
        answers two `shouldBe` answers r

    it "FR-EYR-020 FR-EYR-102 失効した者が書いたなら、除外して、追記を止めない" do
        (r, disk) <- onDisk emptyDisk \store -> do
            r <- founded store
            says r (dismissing r) >>= outcome
        (one, _) <- placing "deputy" (numbered 71 (following disk (rootOf r) (rootOf r) 1 unheard)) disk
        troubles one `shouldBe` []
        [() | BeyondBoundary _ <- Map.elems (judgements (calculated one))] `shouldBe` [()]
        (position one, reading (calculated one)) `shouldBe` (position r, reading (calculated r))
        [i | i <- Map.keys (judgements (calculated one)), entryOf one i == Nothing]
            `shouldSatisfy` ((== 1) . length)

    it "FR-EYR-116 失効した者のコミットでも、裏書きされたら、知らない型を無視しない" do
        (r, disk) <- onDisk emptyDisk \store -> do
            r <- founded store
            says r (dismissing r) >>= outcome
        (one, later) <- placing "deputy" (numbered 71 (following disk (rootOf r) (rootOf r) 1 unheard)) disk
        let
            excluded = [i | (i, BeyondBoundary _) <- Map.toList (judgements (calculated one))]
        strange' <- case excluded of
            [i] -> pure i
            _ -> fail "除外されたものが一つではない"
        (two, _) <-
            placing
                "founder"
                (numbered 72 (following later (rootOf r) strange' 0 (banking (Deposit 0 0 1))))
                later
        length (troubles two) `shouldBe` 2
        answers two `shouldBe` answers r

    it "FR-EYR-027 署名が偽りなら、知らない型とは言わず、偽りと言う" do
        (r, disk) <- onDisk emptyDisk founded
        (one, _) <- placing "founder" (numbered 71 (following disk (rootOf r) (rootOf r) 1 unheard)) disk
        [reason | Rejected _ reason <- troubles one] `shouldBe` [BadSignature]
        length (troubles one) `shouldBe` 1

    it "設計書 5.4 読めない登録に頼る著者を、登録のない者とは言わない" do
        (r, disk) <- onDisk emptyDisk founded
        (one, later) <-
            placing "founder" (numbered 71 (following disk (rootOf r) (rootOf r) 0 unheard)) disk
        let
            hidden = strangeIn one
        (two, _) <-
            placing "newcomer" (numbered 72 (following later hidden hidden 0 (banking (Deposit 0 0 1)))) later
        [missing | Orphaned _ missing <- troubles two] `shouldBe` [Set.singleton hidden]
        length (troubles two) `shouldBe` 2
    where
        strangeIn r = foldr const (rootOf r) [i | NotUnderstood i _ <- troubles r]
