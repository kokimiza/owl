-- | 失効した端末の書いた分の、容量の上限（FR-EYR-123、設計書 5.8）。
module ShedSpec (spec) where

import Data.Foldable (for_)
import Data.List.NonEmpty (NonEmpty (..))
import Test.Hspec

import Data.ByteString qualified as BS
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Exchanging
import Eyrie
import Eyrie.Format.Body
import Eyrie.Format.Commit (bodyOf, identityOf)
import Eyrie.Format.Pack (renderPack)
import Eyrie.Record (CommitRef (..), heads)
import Eyrie.Store
import Eyrie.Testing.Bank
import Eyrie.Testing.Disk
import Eyrie.Testing.Passbook
import Passbooks
import Placing
import Sharing


spec :: Spec
spec = describe "容量の上限" do
    it "FR-EYR-123 上限を超えた分を捨てる。量は上限で止まり、状態は変わらず、件数と量を示す" do
        (whole, disk) <- flooded 20
        for_ [pure, (>>= outcome) . pack] \arranged -> do
            (_, arrangedDisk) <- onDisk disk \store -> opening store >>= arranged
            (r, later) <- onDisk arrangedDisk \store -> opening store >>= shedding 5_000
            outcomeOf r `shouldBe` outcomeOf whole
            size' whole - size' r `shouldBe` countOf r
            countOf r `shouldSatisfy` (> 0)
            looseBytes r later `shouldSatisfy` (\n -> n <= 5_000 && n > 3_000)
            Map.keys (letGoBy (discarded r)) `shouldBe` [theDeputy r]
            -- 中身のあった分だけ、減っている
            sum (snd <$> letGoBy (discarded r)) + looseBytes r later `shouldBe` looseBytes whole disk
            again <- fst <$> onDisk later opening
            (answers again, discarded again) `shouldBe` (answers r, discarded r)

    it "FR-EYR-123 何度かに分けて捨てても、すべてを数える" do
        (whole, disk) <- flooded 8
        (first', later) <- onDisk disk \store -> opening store >>= shedding 3_000
        (second', _) <- onDisk later \store -> opening store >>= shedding 0
        (countOf first' > 0, countOf first' < 8, countOf second') `shouldBe` (True, True, 8)
        sum (snd <$> letGoBy (discarded second')) `shouldBe` looseBytes whole disk

    it "FR-EYR-123 上限までなら、何も書かない" do
        (_, disk) <- flooded 3
        (r, later) <- onDisk disk \store -> opening store >>= shedding 1_000_000
        filesOf later `shouldBe` filesOf disk
        discarded r `shouldBe` Tally Map.empty 0

    it "FR-EYR-025 捨てたものの一覧は、暗号化してある" do
        (_, disk) <- flooded 3
        (_, later) <- onDisk disk \store -> opening store >>= shedding 0
        case Map.lookup (placeOf DiscardsFile) (filesOf later) of
            Nothing -> expectationFailure "一覧がない"
            Just bytes -> for_ ["commits", "author", "digest", "size"] \w -> bytes `shouldSatisfy` (not . BS.isInfixOf w)
        (r, _) <- onDisk (damageFile (placeOf DiscardsFile) spoil later) (openingWith custodian)
        fmap warnings (either (const Nothing) Just r) `shouldBe` Just [DiscardsUnread]

    it "FR-EYR-123 捨てた著者の分は、もう送られてこない。ほかの著者の分は届く" do
        (_, disk) <- flooded 8
        (_, small) <- onDisk disk \store -> opening store >>= shedding 0
        (_, more) <- onDisk disk \store -> opening store >>= deposits 2
        hello <- greeting small
        sent <- replies hello more
        length (concatMap commitsOf sent) `shouldBe` 2

    it "FR-EYR-116 FR-EYR-123 捨てた後に裏書きが届くと、受け取り直して、捨てなかった端末と同じ状態になる" do
        (_, disk) <- flooded 6
        (_, small) <- onDisk disk \store -> opening store >>= shedding 0
        (whole, endorsed) <- onDisk disk \store -> do
            r <- opening store
            newest <- lastOf (deputies r disk)
            endorse
                r
                (CommitRef newest)
                (theFounder r)
                (signerFor "founder")
                (draftOf (banking (Deposit 0 0 5) :| []))
                >>= outcome
        hello <- greeting small
        -- 伝文が細かく分かれても、同じ結果になる
        for_ [2_000, 16 * 1024 * 1024] \limit -> do
            sent <- fst <$> onDisk endorsed (\store -> opening store >>= \r -> collectedWithin limit r hello)
            (r, later) <- onDisk small \store -> opening store >>= \r -> receiving r theFounder sent >>= shedding 0
            answers r `shouldBe` answers whole
            discarded r `shouldBe` Tally Map.empty 0
            again <- fst <$> onDisk later opening
            discarded again `shouldBe` Tally Map.empty 0

    it "上限を大きくすると、もう一度受け取れる" do
        (whole, disk) <- flooded 6
        (_, small) <- onDisk disk \store -> opening store >>= shedding 0
        (_, still) <- onDisk small \store -> opening store >>= shedding 1_000
        greeting still >>= (`replies` disk) >>= \sent -> length (concatMap commitsOf sent) `shouldBe` 0
        -- 前に捨てた分と、残した分を合わせて収まるまでは、受け取らない
        (_, partly) <- onDisk disk \store -> opening store >>= shedding 3_000
        for_ [pure, (>>= outcome) . pack] \arranged -> do
            (_, arrangedDisk) <- onDisk partly \store -> opening store >>= arranged
            (r', _) <- onDisk arrangedDisk \store -> opening store >>= shedding (looseBytes whole disk - 1)
            countOf r' `shouldSatisfy` (> 0)
            (r'', _) <- onDisk arrangedDisk \store -> opening store >>= shedding (looseBytes whole disk)
            countOf r'' `shouldBe` 0
        (_, wider) <- onDisk small \store -> opening store >>= shedding 100_000
        sent <- greeting wider >>= (`replies` disk)
        (r, _) <- onDisk wider \store -> opening store >>= \r -> receiving r theFounder sent >>= shedding 100_000
        answers r `shouldBe` answers whole

    it "EI-1 FR-EYR-045 途中で止まっても、履歴は壊れず、もう一度捨てれば上限に収まる" do
        (whole, plain) <- flooded 5
        (_, packed) <- onDisk plain \store -> opening store >>= pack >>= outcome
        for_ [plain, packed] \disk ->
            everyEnd disk trimming \done end -> do
                (reopened, tidy') <- onDisk end (openingWith custodian)
                r <- either (fail . show) (pure . result) reopened
                troubles r `shouldBe` []
                outcomeOf r `shouldBe` outcomeOf whole
                size' whole - size' r `shouldBe` countOf r
                -- 捨てる途中だったものは、開いたときに消し終える
                filter (`Map.notMember` judgements (calculated r)) (map fst (sealedIn tidy')) `shouldBe` []
                for_ done \(Done r' _) -> answers r `shouldBe` answers r'
                (final, last') <- onDisk tidy' \store -> opening store >>= shedding 1_500
                looseBytes final last' `shouldSatisfy` (<= 1_500)

    it "FR-EYR-020 知らない型のコミットの祖先は、捨てない" do
        (whole, disk) <- flooded 5
        let
            theirs = deputies whole disk
        third <- lastOf (take 3 theirs)
        (r, later) <- placing "founder" (numbered 90 (following disk (rootOf whole) third 0 unheard)) disk
        length (troubles r) `shouldBe` 1
        (left, _) <- onDisk later \store ->
            openingWith custodian store >>= either (fail . show) (shedding 0 . result)
        length (troubles left) `shouldBe` 1
        map (`Map.member` judgements (calculated left)) theirs `shouldBe` [True, True, True, False, False]
        -- 渡すときも、もう受け取らない著者のものでも、その祖先は渡す
        (_, small) <- onDisk disk \store -> opening store >>= shedding 0
        hello <- greeting small
        (sent, _) <- onDisk later \store -> openingWith custodian store >>= either (fail . show) ((`collected` hello) . result)
        length (concatMap commitsOf sent) `shouldBe` 4

    it "FR-EYR-101 欠けたまとめたファイルからは、捨てる途中のものも除かない。欠けた跡を残す" do
        (r, disk) <- flooded 3
        (_, small) <- onDisk disk \store -> opening store >>= shedding 0
        newest <- lastOf (deputies r disk)
        let
            broken = BS.dropEnd 1 (renderPack ([e | (i, e) <- sealedIn disk, i == newest] <> ["もう一つ"]))
            path = placeIn Packs "00000000000000000000000000000001"
        (reopened, later) <- onDisk (putFile path broken small) (openingWith custodian)
        fmap (length . troubles . result) (either (const Nothing) Just reopened) `shouldBe` Just 1
        Map.lookup path (filesOf later) `shouldBe` Just broken

    it "使えないコミットがある間は、捨てない" do
        (r, disk) <- flooded 3
        path <- pathOf . nameFor disk <$> lastOf (deputies r disk)
        (attempt, untouched) <- onDisk (damageFile path spoil disk) \store ->
            openingWith custodian store >>= either (fail . show) (\(Done r' _) -> shed r' (theFounder r') 0)
        fmap (const ()) attempt `shouldBe` Left ShedUnsound
        filesOf untouched `shouldBe` filesOf (damageFile path spoil disk)

    it "一覧に封をする鍵がなければ、何も捨てない" do
        (_, disk) <- flooded 3
        (attempt, later) <- onDisk disk \store -> opening store >>= \r -> shed r (theDeputy r) 0
        fmap (const ()) attempt `shouldBe` Left ShedNoKey
        filesOf later `shouldBe` filesOf disk

    it "ほかの書き手が進めていたら、何も捨てない" do
        (_, disk) <- flooded 3
        _ <- onDisk disk \store -> do
            old <- opening store
            _ <- deposits 1 old
            attempt <- shed old (theFounder old) 0
            fmap (const ()) attempt `shouldBe` Left ShedOvertaken
        pure ()
    where
        trimming store =
            openingWith custodian store >>= \case
                Left failure -> pure (Left (show failure))
                Right (Done r _) -> either (Left . show) Right <$> shed r (theFounder r) 1_500
        size' = Map.size . judgements . calculated
        countOf r = sum (fst <$> letGoBy (discarded r))
        shedding allowance r = shed r (theFounder r) allowance >>= outcome
        excludedIn r = Map.keysSet (Map.filter (not . isAdopted) (judgements (calculated r)))
        outcomeOf r =
            (heads r, reading (calculated r), Map.filter isAdopted (judgements (calculated r)))
        looseBytes r disk =
            sum [BS.length e | (i, e) <- sealedIn disk, Set.member i (excludedIn r)]
        lastOf = foldr (const . pure) (fail "一つもない") . reverse
        -- 失効した端末が書いた列。古い順
        deputies r disk = go (rootOf r)
            where
                children =
                    Map.fromListWith
                        (<>)
                        [ (p, [identityOf c])
                        | c <- stored disk
                        , Set.member (identityOf c) (excludedIn r)
                        , EventsBody _ _ (p, _) _ _ <- [bodyContent (bodyOf c)]
                        ]
                go i = foldMap (\c -> c : go c) (Map.findWithDefault [] i children)
        greeting disk =
            fst
                <$> onDisk
                    disk
                    (\store -> opening store >>= \r -> greet r (theFounder r) >>= either (fail . show) (pure . toSend))
        replies hello disk = fst <$> onDisk disk (\store -> opening store >>= (`collected` hello))


-- | 失効した端末が、根の上に n 件を書いた記録。
flooded :: Int -> IO (Passbook, Disk)
flooded n = do
    (_, base) <- onDisk emptyDisk founded
    flood <-
        fst <$> onDisk base \store -> do
            r <- opening store
            let
                writing earlier i = do
                    now <- earlier
                    at <- sole now
                    saysAs "deputy" (theDeputy r) now at (banking (Deposit 0 0 i) :| []) >>= outcome
            foldl' writing (pure r) [1 .. n] >>= (`sending` r)
    onDisk base \store -> do
        r <- opening store
        r' <- says r (dismissing r) >>= outcome
        recordNow <$> taking r' flood
