-- | 利用側が知らない型のコミット（設計書 5.4、FR-EYR-020）。
module StrangeSpec (spec) where

import Data.List.NonEmpty (NonEmpty (..))
import Test.Hspec

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Eyrie
import Eyrie.Open (openRecord)
import Eyrie.Record (Done (..), heads)
import Eyrie.Testing.Bank
import Eyrie.Testing.Disk
import Eyrie.Testing.Passbook
import Passbooks
import Placing
import Sharing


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
        (heads one, reading (calculated one)) `shouldBe` (heads r, reading (calculated r))
        unheard' <- traverse (entryIn one) (Map.keys (judgements (calculated one)))
        length (filter (== Nothing) unheard') `shouldBe` 1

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

    it "FR-EYR-020 読めないものがある記録にも取り込め、読めないものも、読める相手に渡せる" do
        (r, disk) <- onDisk emptyDisk founded
        (one, held') <-
            placing "founder" (numbered 71 (following disk (rootOf r) (rootOf r) 0 unheard)) disk
        (_, side) <-
            sealing "deputy" (numbered 72 (following held' (rootOf r) (rootOf r) 1 (banking (Deposit 0 0 3))))
        (_, child) <-
            sealing
                "deputy"
                (numbered 73 (following held' (rootOf r) (strangeIn one) 1 (banking (Deposit 0 0 4))))
        (sent, _) <- onDisk held' \store -> do
            two <- openingWith custodian store >>= either (fail . show) (pure . result)
            got <- taking two [child, side]
            length (troubles (recordNow got)) `shouldBe` 2
            Set.size (added got) `shouldBe` 2
            reopened <- opening store
            troubles reopened `shouldBe` troubles (recordNow got)
            answers reopened `shouldBe` answers (recordNow got)
            everythingFor (recordNow got) (summary r)
        length sent `shouldBe` 3
        _ <- onDisk disk \store -> do
            Done able _ <- openRecord understanding custodian store >>= either (fail . show) pure
            got <- importCommits able sent >>= outcome
            troubles (recordNow got) `shouldBe` []
            Set.size (added got) `shouldBe` 3
        pure ()

    it "FR-EYR-116 除外していたものへの裏書きが後から届いたら、除外をやめて、読めないものとする" do
        (r, disk) <- onDisk emptyDisk \store -> do
            r <- founded store
            says r (dismissing r) >>= outcome
        (one, held') <- placing "deputy" (numbered 71 (following disk (rootOf r) (rootOf r) 1 unheard)) disk
        let
            excluded = [i | (i, BeyondBoundary _) <- Map.toList (judgements (calculated one))]
        (_, backing) <-
            sealing
                "founder"
                ( numbered
                    72
                    (following held' (rootOf r) (foldr const (rootOf r) excluded) 0 (banking (Deposit 0 0 1)))
                )
        _ <- onDisk held' \store -> do
            two <- opening store
            got <- taking two [backing]
            length (troubles (recordNow got)) `shouldBe` 2
            Map.keys (changed got) `shouldBe` []
            reopened <- opening store
            troubles reopened `shouldBe` troubles (recordNow got)
            answers reopened `shouldBe` answers (recordNow got)
        pure ()
    where
        strangeIn r = foldr const (rootOf r) [i | NotUnderstood i _ <- troubles r]
        -- 新しい版の利用側。知らなかった型を、メモとして読む
        understanding =
            passbook {
                decodeEvent = \e ->
                    decodeEvent passbook (if typeName e == "tomorrow" then e {typeName = "note"} else e)
                }
