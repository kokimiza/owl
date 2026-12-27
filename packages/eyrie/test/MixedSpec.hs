-- | 二つのダイジェストの方式が混ざった履歴（FR-EYR-108）。
module MixedSpec (spec) where

import Data.Foldable (for_)
import Data.List (isPrefixOf, subsequences)
import Data.List.NonEmpty (NonEmpty (..))
import Test.Hspec

import Data.ByteString qualified as BS
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Exchanging
import Eyrie
import Eyrie.Establish (createRecord)
import Eyrie.Format.Body
import Eyrie.Format.Commit (bodyOf)
import Eyrie.Open (openRecord, openRecordTo)
import Eyrie.Testing.Bank
import Eyrie.Testing.Disk
import Eyrie.Testing.Passbook
import Passbooks
import Placing
import Sharing


spec :: Spec
spec = describe "ダイジェストの方式が混ざった履歴" do
    it "FR-EYR-108 新しい方式のコミットは古い方式の親を指し、古いコミットの識別子は変わらない" do
        (before', disk) <- onDisk emptyDisk \store -> founded store >>= deposits 2
        (r, _) <- onDisk disk \store -> openingAs younger store >>= deposits 2
        let
            ids = Map.keysSet (judgements (calculated r))
            old = Map.keysSet (judgements (calculated before'))
        old `Set.isSubsetOf` ids `shouldBe` True
        Set.map digestName (Set.difference ids old) `shouldBe` Set.singleton secondMethod
        Set.map digestName old `shouldNotBe` Set.singleton secondMethod

    it "FR-EYR-108 FR-EYR-129 写しがあるとき、ないとき、一部だけのときで、開いた結果が一致する" do
        disk <- mixed
        let
            local = [p | p <- Map.keys (filesOf disk), "book/local/" `isPrefixOf` p]
        length local `shouldBe` 4
        (exact, _) <- onDisk disk \store -> openRecordTo Whole elder custodian store >>= outcome
        methodsIn exact `shouldBe` 2
        (copied, _) <- onDisk disk \store -> openRecord elder keyless store >>= outcome
        answers copied `shouldBe` answers exact
        for_ (subsequences local) \gone -> do
            (r, _) <- onDisk (foldl' (flip dropFile) disk gone) (openingAs elder)
            answers r `shouldBe` answers exact

    it "FR-EYR-108 計算できない方式を含む写しは、使わない。自分で確かめられないコミットを、受け入れない" do
        disk <- mixed
        (byKeyless, _) <- onDisk disk (openRecord passbook keyless)
        either (const True) (const False) byKeyless `shouldBe` True
        (exact, _) <- onDisk disk (openRecordTo Whole passbook custodian)
        (r, _) <- onDisk disk (openRecord passbook custodian)
        whole <- either (fail . show) (pure . result) exact
        now <- either (fail . show) (pure . result) r
        answers now `shouldBe` answers whole
        methodsIn now `shouldBe` 1
        [() | Unreadable _ (Newer (DigestMethod m)) <- take 1 (troubles now), m == secondMethod]
            `shouldBe` [()]

    it "FR-EYR-108 どちらの方式のコミットも、改変を見つける" do
        disk <- fst <$> unpacked'
        let
            files = [p | p <- Map.keys (filesOf disk), "book/commits/" `isPrefixOf` p]
        length files `shouldBe` 7
        for_ files \path -> do
            (r, _) <-
                onDisk
                    (damageFile path (\b -> BS.dropEnd 1 b <> BS.map (+ 1) (BS.takeEnd 1 b)) disk)
                    (openRecord elder custodian)
            either (const True) (not . null . troubles . result) r `shouldBe` True

    it "FR-EYR-108 鍵を持つ者が、同じ名前で中身を差し替えても、子から切り離される" do
        (disk, r) <- unpacked'
        let
            pointed = Set.fromList [i | c <- stored disk, EventsBody _ (i, _) _ _ <- [bodyContent (bodyOf c)]]
            replaceable = Set.toList (Set.delete (rootOf r) pointed)
        Set.map digestName (Set.fromList replaceable) `shouldSatisfy` ((== 2) . Set.size)
        for_ replaceable \i -> do
            let
                body = following disk (rootOf r) (rootOf r) 0 (banking (Deposit 0 0 7))
                name = nameFor disk i
            (_, bytes) <- sealing "founder" body {bodyName = name}
            (r', _) <- onDisk (putFile (pathOf name) bytes disk) (openRecord elder custodian)
            opened' <- either (fail . show) (pure . result) r'
            Map.member i (judgements (calculated opened')) `shouldBe` False
            [() | Orphaned _ missing <- troubles opened', Set.member i missing] `shouldNotBe` []

    it "FR-EYR-108 知らない方式のコミットは、断らずに待ち、読めるようになれば履歴に入る" do
        (_, base) <- onDisk emptyDisk founded
        (whole, theirs') <- onDisk base \store -> openingAs younger store >>= deposits 2
        (sent, _) <- onDisk theirs' \store -> openingAs younger store >>= (`everythingFor` Set.empty)
        _ <- onDisk base \store -> do
            got <- opening store >>= (`taking` sent)
            turnedAway got `shouldBe` []
            Map.size (waiting (recordNow got)) `shouldBe` 2
            Map.size (judgements (calculated (recordNow got))) `shouldBe` 1
            again' <- openingAs elder store >>= (`importCommits` []) >>= outcome
            answers (recordNow again') `shouldBe` answers whole
            waiting (recordNow again') `shouldBe` Map.empty
        pure ()

    it "FR-EYR-108 根から新しい方式で書いた記録でも、解決・挨拶・証言・捨てたものの一覧が通る" do
        (_, base) <- onDisk emptyDisk \store ->
            createRecord younger custodian store bookName 0 (signerFor "founder") (foundingFor bookName)
                >>= outcome
        let
            using = openingAs younger
            deposit by who r at amount = saysAs by (who r) r at (banking (Deposit 0 0 amount) :| []) >>= outcome
            byDeputy amount =
                fst <$> onDisk base \store -> do
                    r <- using store
                    r' <- deposit "deputy" theDeputy r (rootOf r) amount
                    everythingFor r' (summary r)
        flood <- byDeputy 1
        other <- byDeputy 3
        _ <- onDisk base \store -> do
            r <- using store
            apart <- deposit "founder" theFounder r (rootOf r) 2 >>= fmap recordNow . (`taking` other)
            solved <-
                resolve apart (theFounder r) (signerFor "founder") (Choice Set.empty Null Null) >>= outcome
            at <- sole solved
            r1 <- saysAs "founder" (theFounder r) solved at (dismissing solved) >>= outcome
            one <- attest r1 (theFounder r) (signerFor "founder") [] >>= either (fail . show) pure
            attest r1 (theFounder r) (signerFor "founder") [] `shouldReturn` Right one
            compareWith r1 (theFounder r) (Just one) `shouldReturn` Right SameAsControl
            hello <- toSend <$> (greet r1 (theFounder r) >>= either (fail . show) pure)
            collected r1 hello >>= (`shouldBe` []) . concatMap commitsOf
            r2 <- recordNow <$> taking r1 flood
            r3 <- shed r2 (theFounder r) 0 >>= outcome
            sum (fst <$> letGoBy (discarded r3)) `shouldBe` 1
            again' <- using store
            discarded again' `shouldBe` discarded r3
            answers again' `shouldBe` answers r3
            Set.map digestName (Map.keysSet (judgements (calculated again')))
                `shouldBe` Set.singleton secondMethod
        pure ()
    where
        methodsIn r = Set.size (Set.map digestName (Map.keysSet (judgements (calculated r))))


-- | 鍵の置き場に、端末の鍵だけがある。
keyless :: Custody
keyless = custodian {findKey = const (pure (Right Nothing))}


-- | 二つの方式を交互に書いた記録。
unpacked' :: IO (Disk, Passbook)
unpacked' = do
    (_, one) <- onDisk emptyDisk \store -> founded store >>= deposits 2
    (_, two) <- onDisk one \store -> openingAs younger store >>= deposits 2
    (r, three) <- onDisk two \store -> openingAs elder store >>= deposits 2
    pure (three, r)


-- | まとめたファイルを二つ置き、写しを作り終えたもの。
mixed :: IO Disk
mixed = do
    (disk, _) <- unpacked'
    (_, first') <- onDisk disk \store -> openingAs elder store >>= pack >>= outcome
    (_, second') <- onDisk first' \store -> openingAs younger store >>= deposits 2 >>= pack >>= outcome
    snd <$> onDisk second' (openingAs elder)
