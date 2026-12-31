-- | 値の抹消（FR-EYR-030〜034、設計書 4.5、EI-7）。
module ErasureSpec (spec) where

import Data.Foldable (for_, toList, traverse_)
import Data.IORef
import Data.List.NonEmpty (NonEmpty (..))
import Test.Hspec

import Data.ByteString qualified as BS
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Eyrie
import Eyrie.Record (Done (..), heads)
import Eyrie.Store
import Eyrie.Testing.Bank
import Eyrie.Testing.Disk
import Eyrie.Testing.Passbook
import FormatSamples (expected, isLeftWith)
import Passbooks


spec :: Spec
spec = describe "抹消" do
    it "FR-EYR-031 宣言すると、値とソルトがどのファイルからも消え、ほかの値と、識別子と、状態は変わらない" do
        for_ [pure, (>>= outcome) . pack] \arranged -> do
            ((r, target, other), disk) <- onDisk emptyDisk \store -> do
                (r1, target) <- founded store >>= note "消す"
                (r2, other) <- note "残す" r1
                (,target,other) <$> arranged r2
            withValues disk `shouldMatchList` [Written "消す", Written "残す"]
            (later, erased) <- onDisk disk \store -> do
                r' <- opening store >>= (`says` (erasing target :| [])) >>= outcome
                readValue r' target `shouldReturn` Right Erased
                readValue r' other `shouldReturn` Right (Present (Written "残す"))
                pure r'
            withValues erased `shouldBe` [Written "残す"]
            Map.restrictKeys (judgements (calculated later)) (Map.keysSet (judgements (calculated r)))
                `shouldBe` judgements (calculated r)
            stateOf later `shouldBe` stateOf r
            (reopened, _) <- onDisk erased opening
            answers reopened `shouldBe` answers later
            notArrived reopened `shouldBe` Set.empty

    it "EI-3 値があるかどうかを、規則に渡さない。抹消の前と後で、同じ中身が渡る" do
        ((earlier, i), disk) <- onDisk emptyDisk \store -> do
            (r, ref) <- founded store >>= note "消す"
            before' <- entryIn r (valueIn ref)
            pure ((before', ref), ref)
        ((), _) <- onDisk disk \store -> do
            r <- opening store >>= (`says` (erasing i :| [])) >>= outcome
            after' <- entryIn r (valueIn i)
            after' `shouldBe` fst earlier
            fmap spoken after' `shouldBe` Just [Noting i]
        pure ()

    it "FR-EYR-031 規則が採用しない宣言では、何も消えない" do
        ((left, target), base) <- onDisk emptyDisk \store -> do
            r <- founded store
            note "守る" r
        ((), later) <- onDisk base \store -> do
            r <- opening store
            -- メモを知らない分岐から宣言する
            h <- sole left
            result' <- saysAs "deputy" (theDeputy r) r h (erasing target {valueIn = unknown h} :| [])
            fmap (const ()) result' `isLeftWith` NotAdopted (Violates (UnknownValue (unknown h)))
        withValues later `shouldBe` [Written "守る"]

    it "EI-7 宣言を知らない書き手が、同時にまとめていても、値は残らない" do
        (target, disk) <- onDisk emptyDisk \store -> do
            (r, target) <- founded store >>= note "消す"
            stale <- opening store
            _ <- pack stale >>= outcome
            -- r は、まとめたことを知らない。開き直して宣言し、それを知らない古い値で、もう一度まとめる
            now <- opening store
            _ <- says now (erasing target :| []) >>= outcome
            _ <- pack r >>= outcome
            pure target
        withValues disk `shouldBe` []
        (r, _) <- onDisk disk opening
        ((), _) <- onDisk disk \_ -> readValue r target `shouldReturn` Right Erased
        pure ()

    it "EI-7 宣言の後で、値の付いた元のファイルが戻ってきても、開くときに消す" do
        (target, earlier) <- onDisk emptyDisk \store -> snd <$> (founded store >>= note "消す")
        (_, erased) <- onDisk earlier \store -> opening store >>= (`says` (erasing target :| [])) >>= outcome
        let
            restored = foldl' (\d (p, b) -> putFile p b d) erased (Map.toList (filesOf earlier))
        withValues restored `shouldBe` [Written "消す"]
        (r, later) <- onDisk restored opening
        withValues later `shouldBe` []
        Set.member target (erasures r) `shouldBe` True

    it "FR-EYR-040 宣言の後の消す作業に失敗しても、宣言は確定していて、次に開いたときに消える" do
        (target, earlier) <- onDisk emptyDisk \store -> snd <$> (founded store >>= note "消す")
        calm <- withDisk NoMishap earlier \store -> opening store >>= (`says` (erasing target :| []))
        failed <-
            traverse
                ( \n -> withDisk (FaultAt n) earlier \store ->
                    openingWith custodian store
                        >>= either (const (pure Nothing)) (fmap Just . (`says` (erasing target :| [])) . result)
                )
                [0 .. operations calm]
        let
            unfinished =
                [leaves f | f <- failed, Right (Just (Right (Done _ [ErasureUnfinished (Just _)]))) <- [answer f]]
        length [() | disk <- unfinished, not (null (withValues disk))] `shouldSatisfy` (> 3)
        for_ unfinished \disk -> do
            (_, later) <- onDisk disk (openingWith custodian)
            withValues later `shouldBe` []

    it "FR-EYR-031 ほかの書き手が先に消していれば、消せなかったとは言わない" do
        (target, held) <- onDisk emptyDisk \store -> snd <$> (founded store >>= note "消す")
        (_, erased) <- onDisk held \store -> opening store >>= (`says` (erasing target :| [])) >>= outcome
        -- 宣言だけが届いた所を開きかけた書き手。続ける前に、別の書き手が消し終える
        let
            declaredOnly = Map.foldrWithKey putFile erased (filesOf held)
        blocked <- withDisk NoMishap declaredOnly \store -> do
            rewrites <- newIORef (0 :: Int)
            let
                counted w = w {replace = \path bytes -> modifyIORef' rewrites (+ 1) *> replace w path bytes}
                counting = store {exclusively = \act -> exclusively store (act . counted)}
            inside <- exclusively store \_ -> openingWith custodian counting
            opened <- either (fail . show) (either (fail . show) pure) inside
            warnings opened `shouldBe` [ErasureUnfinished (Just InUse)]
            _ <- opening store
            loose <- either (fail . show) (pure . found) =<< list store Commits
            left <- contentsOf store loose
            finishErasure (result opened) >>= outcome'
            -- 消し終えたファイルは、書き直さない
            contentsOf store loose `shouldReturn` left
            readIORef rewrites `shouldReturn` 0
        _ <- ran blocked
        withValues (leaves blocked) `shouldBe` []

    it "EI-7 宣言を知らない書き手が、値をまとめて別のファイルに移しても、探して消す" do
        ((), disk) <- onDisk emptyDisk \store -> do
            (stale, target) <- founded store >>= note "消す"
            -- 宣言は確定したが、消す前に止まった所
            opened <- betweenDeclaringAndErasing store target
            _ <- pack stale >>= outcome
            finishErasure opened >>= outcome'
        withValues disk `shouldBe` []

    it "FR-EYR-031 値のあるファイルを開けなければ、消せなかったと知らせる" do
        ((), disk) <- onDisk emptyDisk \store -> do
            (_, target) <- founded store >>= note "消す"
            loose <- either (fail . show) (pure . found) =<< list store Commits
            opened <- betweenDeclaringAndErasing store target
            for_ [\b -> BS.dropEnd 1 b <> BS.map (+ 1) (BS.takeEnd 1 b), const "junk"] \spoil -> do
                spoilt <- contentsOf store loose
                exclusively store (\w -> for_ spoilt \(p, b) -> replace w p (spoil b)) `shouldReturn` Right ()
                left <- contentsOf store loose
                done <- finishErasure opened
                warnings done `shouldBe` [ErasureUnfinished Nothing]
                contentsOf store loose `shouldReturn` left
        Map.size (filesOf disk) `shouldBe` 4

    it "FR-EYR-101 欠けたまとめは書き直さない。欠けた跡を消すと、破損に気付けなくなる" do
        (target, packed) <- onDisk emptyDisk \store -> do
            (r, target) <- founded store >>= note "消す"
            (r', _) <- note "残す" r
            target <$ (pack r' >>= outcome)
        (_, declaredOn) <- onDisk packed (`betweenDeclaringAndErasing` target)
        let
            packs = filesIn Packs declaredOn
            cut = foldl' (flip (`damageFile` (<> "\0\0\1"))) declaredOn packs
        (opened, later) <- onDisk cut (openingWith custodian)
        fmap warnings opened `shouldSatisfy` either (const False) (== [ErasureUnfinished Nothing])
        filesOf later `shouldBe` filesOf cut

    it "FR-EYR-102 ほかの追記で採否が変わったら、効く宣言も数え直す。開き直したときと同じになる" do
        (target, base) <- onDisk emptyDisk \store -> snd <$> (founded store >>= note "消す")
        (_, left') <- onDisk base \store -> do
            r <- opening store
            h <- sole r
            saysAs "deputy" (theDeputy r) r h (erasing target :| []) >>= outcome
        (_, right') <- onDisk base \store -> opening store >>= (`says` (banking (Deposit 0 0 1) :| [])) >>= outcome
        ((r, seen), disk) <- onDisk (Map.foldrWithKey putFile left' (Map.difference (filesOf right') (filesOf left'))) \store -> do
            both <- opening store
            erasures both `shouldBe` Set.singleton target
            tops <- traverse (\h -> (h,) . fmap spoken <$> entryIn both h) (Set.toList (heads both))
            mine <- case [h | (h, Just [Banking (Deposit 0 0 1)]) <- tops] of
                [h] -> pure h
                _ -> fail "先端がない"
            r <- saysAs "founder" (theFounder both) both mine (revokingDeputy both) >>= outcome
            pure (r, erasures both)
        seen `shouldBe` Set.singleton target
        erasures r `shouldBe` Set.empty
        (reopened, _) <- onDisk disk opening
        erasures reopened `shouldBe` Set.empty
        notArrived reopened `shouldBe` Set.singleton target

    it "FR-EYR-043 EI-7 まとめた方に値が欠けていれば、値のある元のファイルを残す" do
        (target, loose) <- onDisk emptyDisk \store -> snd <$> (founded store >>= note "残る")
        (_, hollow) <- onDisk loose \store -> do
            r <- opening store >>= pack >>= outcome
            says r (erasing target :| []) >>= outcome
        let
            packs = Map.filterWithKey (\p _ -> room p == Within Packs) (filesOf hollow)
        ((), later) <- onDisk (Map.foldrWithKey putFile loose packs) \store -> do
            r <- opening store
            readValue r target `shouldReturn` Right (Present (Written "残る"))
        withValues later `shouldBe` [Written "残る"]

    it "設計書 2.6 宣言のない欠けは、抹消と呼ばず、届いていないと知らせる" do
        (target, full) <- onDisk emptyDisk \store -> snd <$> (founded store >>= note "届かない")
        -- 宣言して消したファイルと、宣言のない履歴を組み合わせる
        (_, erased) <- onDisk full \store -> opening store >>= (`says` (erasing target :| [])) >>= outcome
        let
            hollow = Map.intersection (filesOf erased) (filesOf full)
            mixed = foldl' (\d (p, b) -> putFile p b d) full (Map.toList hollow)
        ((), _) <- onDisk mixed \store -> do
            r <- opening store
            notArrived r `shouldBe` Set.singleton target
            erasures r `shouldBe` Set.empty
            readValue r target `shouldReturn` Right NotArrived
        pure ()

    it "ない番号の値は、抹消とも、届いていないとも言わない" do
        ((), _) <- onDisk emptyDisk \store -> do
            (r, ref) <- founded store >>= note "一つ"
            for_ [1, -1] \n -> readValue r ref {valueNumber = n} `shouldReturn` Left NoSuchValue
        pure ()

    it "FR-EYR-040 宣言した値は、中身がまだファイルに残っていても、見せない" do
        for_ [pure, \r -> pack r >>= outcome] \arranged -> do
            (shown, disk) <- onDisk emptyDisk \store -> do
                (r, target) <- founded store >>= note "消す"
                (kept', _) <- note "残す" r
                _ <- arranged kept'
                _ <- opening store
                between <- betweenDeclaringAndErasing store target
                foldWithValues between (wholeRange between) (\seen _ held -> seen <> toList held) []
                    >>= either (fail . show) pure
            shown `shouldBe` [Written "残す"]
            withValues disk `shouldContain` [Written "消す"]
    where
        stateOf r = case reading (calculated r) of
            Agreed _ s -> Just s
            Conflicted _ -> Nothing
        -- 宣言は確定したが、値を消す前に止まった所を、排他を取れずに開いた書き手
        betweenDeclaringAndErasing store target = do
            r <- opening store
            paths <-
                foldMap (Set.toList . found)
                    <$> traverse (\folder -> list store folder >>= either (fail . show) pure) [Commits, Packs]
            held <- traverse (\p -> (p,) <$> fetch store p) paths
            _ <- says r (erasing target :| []) >>= outcome
            exclusively store (\w -> for_ held \(p, bytes) -> (traverse_ . traverse_) (replace w p) bytes)
                `shouldReturn` Right ()
            inside <- exclusively store \_ -> openingWith custodian store
            opened <- either (fail . show) (either (fail . show) pure) inside
            -- まとめたファイルがあれば、写しも書けない
            filter (/= CopiesUnwritten InUse) (warnings opened) `shouldBe` [ErasureUnfinished (Just InUse)]
            pure (result opened)
        contentsOf store paths =
            Map.toList . Map.mapMaybe id . Map.fromList
                <$> traverse (\p -> (p,) <$> (fetch store p >>= either (fail . show) pure)) (Set.toList paths)
        revokingDeputy r =
            governing (Entrust fresh' (Set.singleton (Enrolled (theFounder r)))) ""
                :| [governing (Revoke (theDeputy r)) ""]
        fresh' = expected "鍵の名前" (sampleRecordKey 2 >>= nameOfKey bookName)
        outcome' done = warnings done `shouldBe` []
        unknown h = maybe h id (commitId (digestName h) (mconcat (replicate 32 "x")))
