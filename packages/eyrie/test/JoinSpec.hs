-- | 分かれた先端を合わせる操作：統合・解決・裏書き（設計書 5.5）。
module JoinSpec (spec) where

import Data.Foldable (for_)
import Data.List.NonEmpty (NonEmpty (..))
import Test.Hspec

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Eyrie
import Eyrie.Record (CommitRef (..), heads)
import Eyrie.Testing.Bank
import Eyrie.Testing.Disk
import Eyrie.Testing.Passbook
import Passbooks
import Placing
import Sharing


spec :: Spec
spec = describe "分かれた先端を合わせる" do
    it "FR-EYR-046 FR-EYR-119 すべての先端を、一つの統合にする。どの端末が作っても同じ" do
        (here, there) <- parted [Deposit 0 0 5] [Deposit 0 0 7]
        (_, aloneDisk) <- onDisk (onlyRoot here) (`foldingIn` 9)
        extra <- everythingIn aloneDisk
        (_, third) <- onDisk here \store -> opening store >>= (`taking` extra)
        toThere <- everythingIn third
        (one, oneDisk) <- onDisk third \store -> opening store >>= \r -> mergeHeads r (theFounder r) >>= outcome
        (two, twoDisk) <- onDisk there \store -> do
            r <- recordNow <$> (opening store >>= (`taking` toThere))
            Set.size (heads r) `shouldBe` 3
            mergeHeads r (theDeputy r) >>= outcome
        Set.size (heads one) `shouldBe` 1
        answers one `shouldBe` answers two
        balanceOf one `shouldBe` Just 121
        -- 互いの統合を受け取っても、増えない
        again <-
            fst <$> onDisk twoDisk \store -> do
                r <- opening store
                sent <- everythingIn oneDisk
                taking r sent
        added again `shouldBe` Set.empty

    it "FR-EYR-046 先端が一つなら、統合も解決も書かない" do
        (_, disk) <- onDisk emptyDisk founded
        (_, later) <- onDisk disk \store -> do
            r <- opening store
            mergeHeads r (theFounder r) >>= (`refused'` NothingToJoin)
            resolve r (theFounder r) (signerFor "founder") (dropping []) >>= (`refused'` NothingToJoin)
        filesOf later `shouldBe` filesOf disk

    it "FR-EYR-052 合わない先端は、統合せずに断る" do
        (here, _) <- parted [Withdrawal 0 0 60] [Withdrawal 0 0 70]
        (_, later) <- onDisk here \store -> do
            r <- opening store
            mergeHeads r (theFounder r) >>= \case
                Left (NotAdopted (DoesNotJoin _)) -> pure ()
                other -> expectationFailure (show (fmap (const ()) other))
        filesOf later `shouldBe` filesOf here

    it "FR-EYR-053 解決は、外したコミットを残したまま、一つの状態にする。もう一台でも同じ" do
        (here, there) <- parted [Withdrawal 0 0 60] [Withdrawal 0 0 70]
        (solved, hereAfter) <- onDisk here \store -> do
            r <- opening store
            let
                dropped = take 1 (Set.toList (heads r))
            r' <- resolve r (theFounder r) (signerFor "founder") (dropping dropped) >>= outcome
            Set.size (heads r') `shouldBe` 1
            setAside (calculated r') `shouldBe` Set.fromList dropped
            Map.keysSet (judgements (calculated r))
                `shouldSatisfy` (`Set.isSubsetOf` Map.keysSet (judgements (calculated r')))
            again' <- opening store
            answers again' `shouldBe` answers r'
            -- 理由は、解決のほかにはない。書いた直後も、写しから開いた後も同じ
            for_ [r', again'] \now -> do
                (sole now >>= entryIn now) >>= (`shouldBe` Just (Written "二重に払っていた")) . fmap because
                entryIn now (rootOf now) >>= (`shouldBe` Just Null) . fmap because
            pure r'
        balanceOf solved `shouldSatisfy` (`elem` [Just 40, Just 30])
        sent <- everythingIn hereAfter
        _ <- onDisk there \store -> do
            got <- opening store >>= (`taking` sent)
            answers (recordNow got) `shouldBe` answers solved
        pure ()

    it "FR-EYR-054 違う選択をした二つの解決は、新しい競合になり、もう一度解決できる" do
        (here, there) <- parted [Withdrawal 0 0 60] [Withdrawal 0 0 70]
        let
            choosing pick store = do
                r <- opening store
                resolve r (theFounder r) (signerFor "founder") (dropping (pick (Set.toList (heads r))))
                    >>= outcome
        (_, one) <- onDisk here (choosing (take 1))
        (_, two) <- onDisk there (choosing (drop 1))
        sent <- everythingIn two
        _ <- onDisk one \store -> do
            r <- recordNow <$> (opening store >>= (`taking` sent))
            Set.size (heads r) `shouldBe` 2
            clashIn r `shouldBe` True
            fmap (const ()) <$> mergeHeads r (theFounder r)
                >>= (`shouldSatisfy` either (const True) (const False))
        pure ()

    it "FR-EYR-116 FR-EYR-103 除外された記録は、裏書きしたときだけ受け入れる" do
        (r, disk, excluded) <- withExcluded (banking (Deposit 0 0 30))
        _ <- onDisk disk \store -> do
            two <- opening store
            saysAs "founder" (theFounder r) two excluded (banking (Deposit 0 0 1) :| [])
                >>= (`refused'` NotAHead)
            backed <-
                endorse
                    two
                    (CommitRef excluded)
                    (theFounder r)
                    (signerFor "founder")
                    (draftOf (banking (Deposit 0 0 1) :| []))
                    >>= outcome
            fmap isAdopted (judgementOf (calculated backed) excluded) `shouldBe` Just True
            Set.size (heads backed) `shouldBe` 2
            answers <$> opening store >>= (`shouldBe` answers backed)
            whole <- mergeHeads backed (theFounder r) >>= outcome
            balanceOf whole `shouldBe` Just 131
        pure ()

    it "FR-EYR-103 採用されたものには、裏書きを使わせない" do
        (_, disk) <- onDisk emptyDisk founded
        (_, later) <- onDisk disk \store -> do
            r <- opening store
            endorse
                r
                (CommitRef (rootOf r))
                (theFounder r)
                (signerFor "founder")
                (draftOf (banking (Deposit 0 0 1) :| []))
                >>= (`refused'` NotExcluded)
        filesOf later `shouldBe` filesOf disk

    it "FR-EYR-145 裏書きしても採用されないものには、裏書きさせない" do
        (r, disk) <- onDisk emptyDisk founded
        (one, bad) <-
            placing
                "founder"
                (numbered 71 (following disk (rootOf r) (rootOf r) 0 (banking (Withdrawal 0 0 100000))))
                disk
        broken <- case [i | (i, Violates _) <- Map.toList (judgements (calculated one))] of
            [i] -> pure i
            other -> fail (show other)
        (_, later) <- onDisk bad \store -> do
            two <- opening store
            endorse
                two
                (CommitRef broken)
                (theFounder r)
                (signerFor "founder")
                (draftOf (banking (Deposit 0 0 1) :| []))
                >>= (`refused'` NotRestorable)
        filesOf later `shouldBe` filesOf bad

    it "FR-EYR-020 知らない型を含むものは、裏書きしない" do
        (r, disk, excluded) <- withExcluded unheard
        (_, later) <- onDisk disk \store -> do
            two <- opening store
            endorse
                two
                (CommitRef excluded)
                (theFounder r)
                (signerFor "founder")
                (draftOf (banking (Deposit 0 0 1) :| []))
                >>= \case
                    Left (Unread (Unknown "tomorrow" _)) -> pure ()
                    other -> expectationFailure (show (fmap (const ()) other))
        filesOf later `shouldBe` filesOf disk
    where
        foldingIn store n = opening store >>= (`says` (banking (Deposit 0 0 n) :| [])) >>= outcome
        refused' got wanted = fmap (const ()) got `shouldBe` Left wanted
        balanceOf r = case reading (calculated r) of
            Agreed _ s -> Map.lookup 0 (balances s)
            Conflicted _ -> Nothing
        clashIn r = case reading (calculated r) of
            Agreed _ _ -> False
            Conflicted _ -> True
        dropping cs = Choice (Set.fromList (map CommitRef cs)) (Written "二重に払っていた") Null Map.empty

        -- 二台が並行して書いた後の、両方を持つ二つのディスク
        parted mine theirs = do
            (_, base) <- onDisk emptyDisk founded
            let
                write who by acts store = do
                    r <- opening store
                    saysAs who (by r) r (rootOf r) (foldr (const . pure) (banking Administer :| []) (map banking acts))
                        >>= outcome
            (_, one) <- onDisk base (write "founder" theFounder mine)
            (_, two) <- onDisk base (write "deputy" theDeputy theirs)
            both <- traverse everythingIn [one, two]
            let
                gathering disk = snd <$> onDisk disk (\store -> opening store >>= (`taking` concat both))
            (,) <$> gathering one <*> gathering two

        -- 失効した端末が、失効の前を装って書いた記録がある
        withExcluded act = do
            (r, disk) <- onDisk emptyDisk \store -> founded store >>= \r -> says r (dismissing r) >>= outcome
            (one, later) <- placing "deputy" (numbered 71 (following disk (rootOf r) (rootOf r) 1 act)) disk
            case [i | (i, BeyondBoundary _) <- Map.toList (judgements (calculated one))] of
                [i] -> pure (r, later, i)
                other -> fail (show other)
