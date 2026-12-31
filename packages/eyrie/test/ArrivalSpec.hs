-- | 取り込みの、届き方と手元の様子がふつうでない場合（設計書 5.3）。
module ArrivalSpec (spec) where

import Data.Foldable (for_, toList)
import Data.IORef
import Data.List.NonEmpty (NonEmpty (..))
import Test.Hspec

import Data.ByteString qualified as BS
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE

import Eyrie
import Eyrie.Format.Commit hiding (Commit)
import Eyrie.Open (openRecord)
import Eyrie.Record (Done (..), heads)
import Eyrie.Store
import Eyrie.Testing.Bank
import Eyrie.Testing.Disk
import Eyrie.Testing.Passbook
import Passbooks
import Placing
import Sharing


spec :: Spec
spec = describe "届き方" do
    it "設計書 2.6 値が二つの写しに分かれて届いたら、合わせる" do
        (ref, whole) <- onDisk emptyDisk \store -> do
            r <- founded store >>= \r -> says r (noting "一" :| [noting "二"]) >>= outcome
            (`ValueRef` 0) <$> sole r
        envelope <- drop 1 <$> everythingIn whole
        halves <-
            traverse (\n -> traverse (recast n (withoutValues (Set.singleton (n - 1)))) envelope) [1, 2]
        for_ [halves, reverse halves] \arriving -> do
            _ <- onDisk (onlyRoot whole) \store -> do
                got <- opening store >>= (`taking` concat arriving)
                notArrived (recordNow got) `shouldBe` Set.empty
                traverse (readValue (recordNow got)) [ref, ref {valueNumber = 1}]
                    `shouldReturn` [Right (Present (Written "一")), Right (Present (Written "二"))]
            pure ()

    it "EI-7 抹消の宣言がある値は、一度もファイルに書かない" do
        ((before', _), whole) <- onDisk emptyDisk \store -> do
            (r, ref) <- founded store >>= note "書かない"
            sent <- everythingFor r Set.empty
            (sent, ref) <$ (says r (erasing ref :| []) >>= outcome)
        declaration <- everythingIn whole
        written <- newIORef []
        _ <- onDisk (onlyRoot whole) \store -> do
            let
                watched = store {exclusively = \act -> exclusively store (act . noticing written)}
            opening watched >>= (`taking` (before' <> declaration))
        files' <- readIORef written
        length files' `shouldBe` 2
        withValues
            ( foldr
                (\(n, bytes) -> putFile (placeIn Commits (show n)) bytes)
                emptyDisk
                (zip [0 :: Int ..] files')
            )
            `shouldBe` []

    it "FR-EYR-026 開いたままで鍵が手に入っても、次の取り込みで入れる" do
        (_, base) <- onDisk emptyDisk founded
        (_, later) <- onDisk base \store -> opening store >>= \r -> says r (dismissing r) >>= outcome
        holding <- newIORef lesser
        _ <- onDisk base \store -> do
            two <-
                openingWith custodian {findKey = \name -> readIORef holding >>= (`findKey` name)} store >>= outcome
            got <- sentTo two later >>= taking two
            added got `shouldBe` Set.empty
            writeIORef holding custodian
            after' <- taking (recordNow got) []
            Set.size (added after') `shouldBe` 1
            waiting (recordNow after') `shouldBe` Map.empty
        pure ()

    it "封をし直しただけの同じコミットで、待つ場所を埋めさせない" do
        (envelopes, base) <- chain 2
        let
            orphan = drop 1 envelopes
        again <- concat <$> traverse (\n -> traverse (recast n id) orphan) [1, 2, 3]
        (_, disk) <- onDisk base \store -> do
            one <- opening store >>= (`taking` orphan)
            two <- taking (recordNow one) again
            Map.size (waiting (recordNow two)) `shouldBe` 1
        length (filesIn Waiting disk) `shouldBe` 1

    it "知らない方式の署名は、偽りと言わず、待たせる。検査できる版で開けば入る" do
        (r, base) <- onDisk emptyDisk founded
        (_, bytes) <-
            sealingAs
                "sample/2"
                "founder"
                (numbered 71 (following base (rootOf r) (rootOf r) 0 (banking (Deposit 0 0 5))))
        let
            newer =
                passbook {
                    checkSignature = \act message signature -> case signatureScheme signature of
                        "sample/2" -> Genuine
                        _ -> checkSignature passbook act message signature
                    }
        _ <- onDisk base \store -> do
            got <- opening store >>= (`taking` [bytes])
            turnedAway got `shouldBe` []
            Map.size (waiting (recordNow got)) `shouldBe` 1
            troubles (recordNow got) `shouldBe` []
            newer' <- openRecord newer custodian store >>= outcome
            again <- importCommits newer' [] >>= outcome
            Set.size (added again) `shouldBe` 1
        pure ()

    it "隔離の場所には上限があり、前からあるものを押し出さない" do
        (_, base) <- onDisk emptyDisk founded
        let
            junk from to = [TE.encodeUtf8 ("junk" <> T.pack (show n)) | n <- [from .. to :: Int]]
        (_, disk) <- onDisk base \store -> do
            one <- opening store >>= (`taking` junk 1 990)
            notHeld one `shouldBe` 0
            two <- taking (recordNow one) (junk 981 1020)
            notHeld two `shouldBe` 20
            length (turnedAway two) `shouldBe` 40
        let
            kept' =
                Set.fromList
                    (toList (Map.restrictKeys (filesOf disk) (Set.fromList (filesIn Refused disk))))
        Set.size kept' `shouldBe` 1000
        Set.isSubsetOf (Set.fromList (junk 1 990)) kept' `shouldBe` True

    it "FR-EYR-101 正しいものを持っていない壊れたコミットは、まとめたファイルから除かない" do
        (_, whole) <- onDisk emptyDisk \store -> founded store >>= deposits 3 >>= pack >>= outcome
        for_ (filesIn Packs whole) \path -> do
            let
                broken = damageFile path spoil whole
            (_, later) <- onDisk broken \store -> do
                two <- openingWith custodian store >>= either (fail . show) (pure . result)
                got <- importCommits two [] >>= either (fail . show) (pure . result)
                troubles (recordNow got) `shouldBe` troubles two
            filesOf later `shouldBe` filesOf broken

    it "構造のおかしい統合は偽りとして外に置き、その上に積んだものは待たせる" do
        (r, disk) <- onDisk emptyDisk \store -> founded store >>= deposits 1
        (wrong, bytes) <- sealing "" (joining disk (Set.insert (rootOf r) (heads r)))
        (_, child) <-
            sealing
                "founder"
                ( numbered
                    71
                    (following (putFile (placeIn Commits "x") bytes disk) (rootOf r) wrong 0 (banking (Deposit 0 0 1)))
                )
        _ <- onDisk disk \store -> do
            got <- opening store >>= (`taking` [bytes, child])
            turnedAway got `shouldBe` [Unfit wrong RelatedParents]
            [ps | Parents ps <- need <$> toList (waiting (recordNow got))] `shouldBe` [Set.singleton wrong]
            answers (recordNow got) `shouldBe` answers r
        pure ()

    it "FR-EYR-040 書き始めた後の失敗は、一部を置いたかもしれないと知らせる" do
        (envelopes, base) <- chain 2
        let
            importing store =
                openingWith custodian store
                    >>= either (const (pure (Left (NotImported Full)))) ((`importCommits` envelopes) . result)
        calm <- withDisk NoMishap base importing
        ends <- traverse (\n -> answer <$> withDisk (FullAt n) base importing) [0 .. operations calm]
        let
            failures' = [failure | Right (Left failure) <- ends]
        length [() | PartlyImported Full <- failures'] `shouldSatisfy` (> 0)
        [failure | failure <- failures', failure `notElem` [PartlyImported Full, NotImported Full]]
            `shouldBe` []

    it "設計書 5.2 上限までずつ取り出し、つなげると、すべてになる" do
        (_, whole) <- onDisk emptyDisk \store -> founded store >>= deposits 9 >>= pack >>= outcome >>= deposits 3
        everything <- everythingIn whole
        _ <- onDisk whole \store -> do
            r <- opening store
            let
                gather ids =
                    envelopesFor r 1000 ids >>= either (fail . show) \batch ->
                        if null (remaining batch)
                            then pure [carried batch]
                            else (carried batch :) <$> gather (remaining batch)
            parts <- gather (lackedBy r Set.empty)
            concat parts `shouldBe` everything
            length parts `shouldSatisfy` (> 2)
            for_ parts \part -> (length part == 1 || sum (map BS.length part) <= 1000) `shouldBe` True
        pure ()

    it "EI-7 宣言の後で、まだ消し終えていない値は、渡さない" do
        (before', whole) <- onDisk emptyDisk \store -> do
            (r, ref) <- founded store >>= note "渡さない"
            sent <- everythingFor r Set.empty
            sent <$ (says r (erasing ref :| []) >>= outcome)
        -- 値の付いた元のファイルが戻ってきて、消す作業もできない
        returned <-
            foldr (\(n, e) -> putFile n e) whole <$> traverse (\e -> (,e) <$> homeOf whole e) before'
        withValues returned `shouldBe` [Written "渡さない"]
        sent <-
            fst <$> onDisk returned \store -> do
                Done r warned <-
                    openingWith custodian store {exclusively = \_ -> pure (Left InUse)} >>= either (fail . show) pure
                warned `shouldBe` [ErasureUnfinished (Just InUse)]
                everythingFor r Set.empty
        length sent `shouldBe` 3
        withValues
            (foldr (\(n, e) -> putFile (placeIn Commits (show n)) e) emptyDisk (zip [0 :: Int ..] sent))
            `shouldBe` []
    where
        lesser = custodyOf bookName (toList (sampleRecordKey 1))
        noticing written w =
            w {
                createNew = \path bytes -> modifyIORef' written (bytes :) *> createNew w path bytes
                , replace = \path bytes -> modifyIORef' written (bytes :) *> replace w path bytes
                }
        homeOf disk e = case stored (putFile (placeIn Commits "x") e emptyDisk) of
            [c] -> pure (pathOf (nameFor disk (identityOf c)))
            _ -> fail "開けない封筒"
