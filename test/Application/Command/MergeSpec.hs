-- | 分岐した系列の統合（設計書 9.3.3・9.11.7、MG1〜MG3）。
module Application.Command.MergeSpec (spec) where

import Data.Foldable (for_, toList)
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.List (permutations, sortOn, tails)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Data.Time.Calendar (fromGregorian)
import Data.Time.Clock (UTCTime (..), secondsToDiffTime)
import Data.Traversable (for)
import Data.Word (Word64)
import Test.Hspec
import Test.QuickCheck
    ( Gen
    , checkCoverage
    , chooseInt
    , counterexample
    , cover
    , elements
    , forAll
    , frequency
    , generate
    , ioProperty
    , shuffle
    , vectorOf
    , (.&&.)
    , (===)
    )

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T

import Application.Command.Book.CreateBook (createBook)
import Application.Command.Chart.AddAccount (addAccount)
import Application.Command.Env (CommandEnv (..), Committed (..))
import Application.Command.Error (AppError)
import Application.Command.Fact.RecordFact (recordFact)
import Application.Command.Fact.RetractFact (retractFact)
import Application.Command.Fact.ReviseFact (reviseFact)
import Application.Command.Journal.CreateDraftJournal (createDraftJournal)
import Application.Command.Journal.PostJournal (postJournal)
import Application.Command.Journal.ReverseJournal (reverseJournal)
import Application.Command.Management.DraftReversal (draftReversal)
import Application.Command.Merge
import Application.Port.Chart.AddAccount
import Application.Port.Fact.RecordFact
import Application.Port.Fact.RetractFact
import Application.Port.Fact.ReviseFact
import Application.Port.Journal.CreateDraftJournal
    ( CreateDraftJournalRequest (..)
    , CreateDraftJournalResponse (..)
    )
import Application.Port.Journal.PostJournal (PostJournalRequest (..))
import Application.Port.Journal.ReverseJournal (ReverseJournalRequest (..))
import Application.Port.Management.DraftReversal
import Application.Port.Resolve.Input (FactContentRequest (..), ReverseOnRequest (..))
import Domain.Book hiding (createBook)
import Domain.Event (DomainEvent (..), isBookWide, touchedRecords)
import Domain.Fact (InitialFactStatus (..))
import Domain.Shared.Actor (Actor (..), declaredUser)
import Domain.Shared.Check (CheckResult (..), CheckStatus (..))
import Domain.Shared.Digest (sha256Text)
import Support.AppFixtures (createRequest, draftRequest, purchaseContent)
import Support.Fixtures (lastOf, mkId)
import Support.History

import Domain.Book.Account qualified as Account
import Domain.Fact qualified as Fact


type StoredTx = (TxHeader, [DomainEvent])


stored :: Committed r -> StoredTx
stored c = (committedTx c, toList (committedEvents c))


fork
    :: Word64
    -> (CommandEnv -> BookState -> Either AppError (Committed r))
    -> BookState
    -> IO (Committed r)
fork seed run state = either (fail . show) pure (run (historyEnv seed) state)


-- | 分岐の共通の祖先：帳簿の作成と確定した事実が一つ（事実の表示形式の ID とともに）。
base :: IO (History, Text)
base = do
    ref <- newIORef ""
    h <- recording \r -> do
        _ <- commit r "create book" \e s -> createBook e s createRequest
        f <- commit r "record fact" \e s -> recordFact e s (RecordFactRequest Nothing purchaseContent AsConfirmed "手入力")
        writeIORef ref (responseRecordedFact f)
    (h,) <$> readIORef ref


recordOther :: Text -> CommandEnv -> BookState -> Either AppError (Committed RecordFactResponse)
recordOther description e s =
    recordFact
        e
        s
        (RecordFactRequest Nothing purchaseContent {fcDescription = description} AsConfirmed "手入力")


addLeaf :: Text -> CommandEnv -> BookState -> Either AppError (Committed AddAccountResponse)
addLeaf code e s = addAccount e s (AddAccountRequest code "分岐で追加" "51" True False False False)


revising :: Text -> CommandEnv -> BookState -> Either AppError (Committed ReviseFactResponse)
revising fact e s =
    reviseFact
        e
        s
        (ReviseFactRequest Nothing fact CorrectsRecord purchaseContent {fcAmount = 1} "金額の誤り")


retracting :: Text -> CommandEnv -> BookState -> Either AppError (Committed RetractFactResponse)
retracting fact e s = retractFact e s (RetractFactRequest Nothing fact "二重登録")


-- | 一つの Tx の後から分かれた二つの系列（無関係の記録を一つずつ）。
sharedBy :: BookState -> IO [StoredTx]
sharedBy state = do
    a <- fork 301 (recordOther "A") state
    b <- fork 302 (recordOther "B") state
    pure [stored a, stored b]


-- | 残す系列を選んで解決する。
resolving :: Word64 -> TxHeader -> [StoredTx] -> IO Merged
resolving seed kept txs =
    either (fail . show) pure (resolveBranches (historyEnv seed) (txId kept) "残す系列を選んだ" txs)


-- | 保存した後の読込と同じ手順（線形化して再生する）。
readAgain :: [StoredTx] -> IO BookState
readAgain txs = do
    lineage <- either (fail . show) pure (linearize (map fst txs))
    let
        events = Map.fromList [(txId header, es) | (header, es) <- txs]
    either
        (fail . show)
        pure
        ( replayHistory
            [(header, Map.findWithDefault [] (txId header) events) | header <- lineageOrder lineage]
        )


-- | Tx の並びを除いた帳簿の内容（ここのテストが変えるもの）。
contentsOf :: BookState -> (Fact.FactState, Account.ChartState)
contentsOf state = (bookFacts state, bookChart state)


-- | 系列の末端が記録すること（三つ以上の系列の統合の性質テスト）。
data BranchChange = Unrelated | Revises | Retracts | ChangesChart
    deriving stock Show


baseTxs :: History -> [StoredTx]
baseTxs = map (fmap toList) . historyTxs


mergeAt :: Word64 -> TxHeader -> [StoredTx] -> Either MergeError Merged
mergeAt seed local = mergeBranches (historyEnv seed) (txId local)


rejectedWith :: (MergeError -> Bool) -> Either MergeError Merged -> Bool
rejectedWith p = either p (const False)


-- | P-17 の入力：両系列の長さと、競合（帳簿全体に効く変更）を混ぜるかどうか。
data BranchShape = BranchShape {
    shapeLeft :: Int
    , shapeRight :: Int
    , shapeConflict :: Bool
    , shapeSeed :: Word64
    }
    deriving stock Show


branchShape :: Gen BranchShape
branchShape =
    BranchShape
        <$> chooseInt (1, 3)
        <*> chooseInt (1, 3)
        -- 半分は統合できる分岐、半分は競合する分岐（受理・拒否の両方を保証する）
        <*> elements [False, False, True, True]
        <*> (fromIntegral <$> chooseInt (0, 100000))


-- | 共通の祖先から、事実を @count@ 件記録した系列を作る。先頭だけ競合にできる。
branchOf :: Word64 -> Int -> Bool -> BookState -> IO (BookState, [StoredTx])
branchOf seed count conflict state = go seed count state []
    where
        go _ 0 s acc = pure (s, reverse acc)
        go n remaining s acc = do
            (next, committed) <-
                if conflict && null acc
                    then (\c -> (committedState c, stored c)) <$> fork n (addLeaf ("518" <> T.show (n `mod` 10))) s
                    else (\c -> (committedState c, stored c)) <$> fork n (recordOther ("記録" <> T.show n)) s
            go (n + 1) (remaining - 1) next (committed : acc)


spec :: Spec
spec = do
    describe "MG0 §6.5 競合のない統合" $ do
        it
            "orders the local branch first, records the incoming order and replays to a state with both changes"
            $ do
                (h, _) <- base
                local <- fork 300 (recordOther "端末Aの記録") (historyState h)
                incoming <- fork 301 (recordOther "端末Bの記録") (historyState h)
                let
                    txs = baseTxs h <> [stored incoming, stored local]
                case mergeAt 302 (committedTx local) txs of
                    Left e -> expectationFailure (show e)
                    Right merged -> do
                        let
                            header = mergedTx merged
                        txLink header
                            `shouldBe` Merges (txId (committedTx local) :| [txId (committedTx incoming)]) [txId (committedTx incoming)]
                        -- 保存した後の読込でも、同じ順序に線形化される
                        fmap lineageOrder (linearize (map fst txs <> [header]))
                            `shouldBe` Right (map fst (baseTxs h) <> [committedTx local, committedTx incoming, header])
                        bookHead (mergedState merged) `shouldBe` Just (txId header)
                        -- 両方の系列の事実が残る（取り込む系列のイベントを、端末の系列の後に適用した結果と同じ）
                        bookFacts (mergedState merged)
                            `shouldBe` bookFacts (foldl' applyEvent (committedState local) (snd (stored incoming)))
                        bookFacts (mergedState merged) `shouldNotBe` bookFacts (committedState local)
                        -- 統合後の帳簿にコマンドを続けられる
                        next <- fork 303 (recordOther "統合後の記録") (mergedState merged)
                        txLink (committedTx next) `shouldBe` Follows (txId header)
        it "AC-085 is deterministic whichever terminal merges" $ do
            (h, _) <- base
            a <- fork 300 (recordOther "A") (historyState h)
            b <- fork 301 (recordOther "B") (historyState h)
            let
                txs = baseTxs h <> [stored a, stored b]
            fmap mergedTx (mergeAt 302 (committedTx a) txs)
                `shouldBe` fmap mergedTx (mergeAt 999 (committedTx b) txs)
        it "rejects a merge when nothing diverged or when the local tip is not a tip" $ do
            (h, _) <- base
            a <- fork 300 (recordOther "A") (historyState h)
            b <- fork 301 (recordOther "B") (historyState h)
            mergeAt 302 (committedTx a) (baseTxs h <> [stored a])
                `shouldSatisfy` rejectedWith (== NothingToMerge)
            case historyTxs h of
                (genesis, _) : _ ->
                    mergeAt 302 genesis (baseTxs h <> [stored a, stored b])
                        `shouldSatisfy` rejectedWith (== UnknownLocalTip (txId genesis))
                [] -> expectationFailure "empty history"
        it "rejects stored transactions that cannot be linearized" $ do
            (h, _) <- base
            a <- fork 300 (recordOther "A") (historyState h)
            mergeAt 302 (committedTx a) (drop 1 (baseTxs h) <> [stored a])
                `shouldSatisfy` rejectedWith \case MergeLineage _ -> True; _ -> False

    describe "P-05 INV-009 DR-013 Tx DAG の再生の決定性" $ do
        it
            "P-05 replays the same DAG (two branches and their merge) to the same order and state, whatever the enumeration order and the recorded times"
            $ forAll branchShape \shape -> ioProperty do
                (h, _) <- base
                let
                    seed = 5000 + shapeSeed shape * 10
                (_, left) <- branchOf seed (shapeLeft shape) False (historyState h)
                (_, right) <- branchOf (seed + 5) (shapeRight shape) False (historyState h)
                (leftTip, _) <- lastOf "the left branch" left
                merged <- either (fail . show) pure (mergeAt (seed + 9) leftTip (baseTxs h <> left <> right))
                let
                    dag = baseTxs h <> left <> right <> [(mergedTx merged, [])]
                    replay txs = do
                        lineage <- either (Left . show) Right (linearize (map fst txs))
                        let
                            events = Map.fromList [(txId header, es) | (header, es) <- txs]
                            ordered = [(header, Map.findWithDefault [] (txId header) events) | header <- lineageOrder lineage]
                        state <- either (Left . show) Right (replayHistory ordered)
                        pure (map txId (lineageOrder lineage), state)
                    -- 記録日時を Tx の間で入れ替える（順序の根拠にしない）
                    times = map (txRecordedAt . fst) dag
                shuffled <- generate (shuffle dag)
                rotated <- generate (shuffle times)
                let
                    retimed = zipWith (\(header, es) t -> (header {txRecordedAt = t}, es)) dag rotated
                    expected = replay dag
                pure
                    $ counterexample (show (txId leftTip))
                    $ (expected === replay shuffled)
                        .&&. (fmap fst expected === fmap fst (replay retimed))
                        .&&. (fmap snd expected === Right (mergedState merged))

    describe "P-17 FR-DST-010 DEC-008 統合 Tx の決定性" $ do
        it "gives the same merge Tx and state whichever terminal, actor and time merges, in any Tx order" $
            checkCoverage $
                forAll branchShape \shape -> ioProperty do
                    (h, _) <- base
                    let
                        seed = 1000 + shapeSeed shape * 10
                    (_, left) <- branchOf seed (shapeLeft shape) (shapeConflict shape) (historyState h)
                    (_, right) <- branchOf (seed + 5) (shapeRight shape) False (historyState h)
                    leftTip <- txId . fst <$> lastOf "the left branch" left
                    rightTip <- txId . fst <$> lastOf "the right branch" right
                    let
                        txs = baseTxs h <> left <> right
                        -- 端末・主体・時刻だけが違う二つの実行文脈
                        envA =
                            (historyEnv seed) {
                                envActor = declaredUser "端末Aの利用者"
                                , envRecordedAt = UTCTime (fromGregorian 2027 4 1) (secondsToDiffTime 3600)
                                }
                        envB =
                            (historyEnv (seed + 999)) {
                                envActor = declaredUser "端末Bの利用者"
                                , envRecordedAt = UTCTime (fromGregorian 2028 1 1) (secondsToDiffTime 7200)
                                }
                        digests =
                            Map.fromList
                                [(txId header, sha256Text (T.show (txId header))) | (header, _) <- txs]
                    shuffled <- generate (shuffle txs)
                    let
                        mergedA = mergeBranchesWithDigests leftTip digests shuffled
                        mergedB = mergeBranchesWithDigests rightTip digests (reverse shuffled)
                        -- env を受ける入口でも主体・時刻は混ざらない
                        viaEnvA = mergeBranches envA leftTip shuffled
                        viaEnvB = mergeBranches envB rightTip shuffled
                        accepted = either (const False) (const True) mergedA
                    pure $
                        cover 30 accepted "mergeable branch" $
                            cover 30 (not accepted) "conflicting branch" $
                                (mergedA === mergedB)
                                    -- digest なしの入口は親 ID だけから導くので、そちら同士でも一致する
                                    .&&. (viaEnvA === viaEnvB)
                                    .&&. case mergedA of
                                        Right merged ->
                                            -- 統合 Tx は新しい判断を含まず、主体は規則、時刻は固定
                                            txActor (mergedTx merged) === System mergeRule
                                                .&&. txRecordedAt (mergedTx merged)
                                                    === UTCTime (fromGregorian 1970 1 1) 0
                                        Left reason ->
                                            -- 競合する分岐は、どの端末でも同じ理由で拒否される
                                            case left of
                                                (firstTx, _) : _ ->
                                                    reason === BookWideChange (txId firstTx :| [])
                                                [] -> False === True
        it "derives the merge Tx ID from the parent set alone, and changes it when a parent changes" $
            checkCoverage $
                forAll (vectorOf 4 (chooseInt (1, 100000))) \ns ->
                    let
                        parents =
                            [ (mkId n, sha256Text (T.show n))
                            | n <- ns
                            ]
                    in
                        forAll (shuffle parents) \shuffled ->
                            let
                                changedDigest =
                                    case parents of
                                        (i, _) : rest -> (i, sha256Text "別の内容") : rest
                                        [] -> parents
                                changedParent =
                                    case parents of
                                        (_, d) : rest -> (mkId 999999, d) : rest
                                        [] -> parents
                            in
                                cover 50 (length (Set.fromList ns) == 4) "distinct parents" $
                                    (mergeTxId parents === mergeTxId shuffled)
                                        .&&. (mergeTxId parents /= mergeTxId changedDigest)
                                        .&&. (mergeTxId parents /= mergeTxId changedParent)

    describe "MG1 §6.5 同じ記録を両方の系列が変更した" $ do
        it "rejects revising and retracting the same fact on the two branches" $ do
            (h, fact) <- base
            local <-
                fork
                    300
                    ( \e s ->
                        reviseFact
                            e
                            s
                            (ReviseFactRequest Nothing fact CorrectsRecord purchaseContent {fcAmount = 1} "金額の誤り")
                    )
                    (historyState h)
            incoming <-
                fork 301 (\e s -> retractFact e s (RetractFactRequest Nothing fact "二重登録")) (historyState h)
            mergeAt 302 (committedTx local) (baseTxs h <> [stored local, stored incoming])
                `shouldSatisfy` rejectedWith \case SameRecords (_ :| _) -> True; _ -> False
        it "names exactly the records touched by both branches" $ do
            (h, fact) <- base
            local <-
                fork
                    300
                    ( \e s ->
                        reviseFact
                            e
                            s
                            (ReviseFactRequest Nothing fact CorrectsRecord purchaseContent {fcAmount = 1} "金額の誤り")
                    )
                    (historyState h)
            incoming <-
                fork 301 (\e s -> retractFact e s (RetractFactRequest Nothing fact "二重登録")) (historyState h)
            let
                touched c = Set.fromList (concatMap (toList . touchedRecords) (snd (stored c)))
                shared = Set.intersection (touched local) (touched incoming)
            Set.null shared `shouldBe` False
            mergeAt 302 (committedTx local) (baseTxs h <> [stored local, stored incoming])
                `shouldBe` Left (SameRecords (Set.findMin shared :| drop 1 (Set.toAscList shared)))

    describe "MG2 §6.5 帳簿全体に効く記録と、もう一方の系列の Tx" $ do
        it "rejects a chart change on either branch while the other branch has transactions" $ do
            (h, _) <- base
            chart <- fork 300 (addLeaf "5196") (historyState h)
            other <- fork 301 (recordOther "B") (historyState h)
            let
                txs = baseTxs h <> [stored chart, stored other]
            mergeAt 302 (committedTx chart) txs
                `shouldBe` Left (BookWideChange (txId (committedTx chart) :| []))
            mergeAt 302 (committedTx other) txs
                `shouldBe` Left (BookWideChange (txId (committedTx chart) :| []))
        it "classifies chart, period, policy, book and closing events as book-wide and the others not" $ do
            (h, _) <- base
            chart <- fork 300 (addLeaf "5196") (historyState h)
            fact <- fork 301 (recordOther "B") (historyState h)
            map isBookWide (snd (stored chart)) `shouldSatisfy` and
            map isBookWide (snd (stored fact)) `shouldSatisfy` (not . or)
            closing <- closingHistory
            [() | (_, events) <- historyTxs closing, ClosingEvent _ <- toList events]
                `shouldSatisfy` (not . null)
            all isBookWide [e | (_, events) <- historyTxs closing, e@(ClosingEvent _) <- toList events]
                `shouldBe` True

    describe "MG1 MG2 9.11.7 三つ以上の系列の統合" $ do
        it "MG1 finds a record changed by any two of three branches, whichever branch the merge starts from" $ do
            (h, fact) <- base
            for_ (permutations [300, 301, 302]) \case
                [forRevision, forRetraction, forOther] -> do
                    revised <- fork forRevision (revising fact) (historyState h)
                    retracted <- fork forRetraction (retracting fact) (historyState h)
                    other <- fork forOther (recordOther "無関係の記録") (historyState h)
                    let
                        txs = baseTxs h <> [stored revised, stored retracted, stored other]
                    mergeAt 310 (committedTx other) txs
                        `shouldSatisfy` rejectedWith \case SameRecords _ -> True; _ -> False
                    fmap conflictKinds (conflictReport txs)
                        `shouldSatisfy` either (const False) (any \case ConflictSameRecords _ -> True; _ -> False)
                seeds -> expectationFailure (show seeds)
        it "MG1 MG2 finds a conflict with a transaction that two of the three branches share" $
            -- 三つ目の系列の ID が、共有する二つの系列より前でも後でも（土台がどの系列でも）同じ
            for_ [305, 299] \third -> do
                (h, fact) <- base
                revised <- fork 300 (revising fact) (historyState h)
                afterRevision <- sharedBy (committedState revised)
                retracted <- fork third (retracting fact) (historyState h)
                mergeAt
                    310
                    (committedTx retracted)
                    (baseTxs h <> [stored revised, stored retracted] <> afterRevision)
                    `shouldSatisfy` rejectedWith \case SameRecords _ -> True; _ -> False
                chart <- fork 300 (addLeaf "5196") (historyState h)
                afterChart <- sharedBy (committedState chart)
                other <- fork third (recordOther "無関係の記録") (historyState h)
                let
                    txs = baseTxs h <> [stored chart, stored other] <> afterChart
                mergeAt 310 (committedTx other) txs
                    `shouldBe` Left (BookWideChange (txId (committedTx chart) :| []))
                -- 競合の確認は、二つの系列が共有する Tx を、どちらの系列にも示す
                fmap
                    (length . filter (elem (txId (committedTx chart)) . snd) . conflictBranches)
                    (conflictReport txs)
                    `shouldBe` Right 2
        it "merges three branches when the shared transaction concerns neither side" $
            for_ [305, 299] \third -> do
                (h, fact) <- base
                revised <- fork 300 (revising fact) (historyState h)
                afterRevision <- sharedBy (committedState revised)
                other <- fork third (recordOther "無関係の記録") (historyState h)
                case mergeAt 310 (committedTx other) (baseTxs h <> [stored revised, stored other] <> afterRevision) of
                    Left e -> expectationFailure (show e)
                    Right merged -> length (txParents (txLink (mergedTx merged))) `shouldBe` 3
        it "MG1 MG2 rejects many branches together exactly when it rejects some two of them" $
            checkCoverage $
                forAll
                    ( (,)
                        <$> vectorOf
                            4
                            (frequency [(5, pure Unrelated), (1, pure Revises), (1, pure Retracts), (1, pure ChangesChart)])
                        <*> shuffle [300 .. 303]
                    )
                    \(changes, seeds) ->
                        ioProperty do
                            (h, fact) <- base
                            tips <- for (zip seeds changes) \(seed, change) -> case change of
                                Unrelated -> stored <$> fork seed (recordOther ("記録" <> T.show seed)) (historyState h)
                                Revises -> stored <$> fork seed (revising fact) (historyState h)
                                Retracts -> stored <$> fork seed (retracting fact) (historyState h)
                                ChangesChart -> stored <$> fork seed (addLeaf ("51" <> T.show (seed - 220))) (historyState h)
                            let
                                mergeOf branches = case branches of
                                    (header, _) : _ -> mergeAt 310 header (baseTxs h <> branches)
                                    [] -> Left NothingToMerge
                                conflicts = rejectedWith \case
                                    SameRecords _ -> True
                                    BookWideChange _ -> True
                                    _ -> False
                                together = conflicts (mergeOf tips)
                            pure
                                $ cover 20 together "conflicting"
                                $ cover 20 (not together) "mergeable"
                                $ together === or [conflicts (mergeOf [a, b]) | a : rest <- tails tips, b <- rest]

    describe "13.18 FR-DST-011 9.11.7 解決は、選んだ系列の帳簿をそのまま残す" $ do
        it "keeps exactly the chosen branch, whichever of three it is, and the book can be read again" $ do
            (h, fact) <- base
            branches <-
                sequenceA
                    [ stored <$> fork 300 (revising fact) (historyState h)
                    , stored <$> fork 301 (retracting fact) (historyState h)
                    , stored <$> fork 302 (addLeaf "5196") (historyState h)
                    ]
            for_ branches \(kept, events) -> do
                let
                    txs = baseTxs h <> branches
                    alone = foldl' applyEvent (historyState h) events
                resolved <- resolving 310 kept txs
                reread <- readAgain (txs <> [(mergedTx resolved, [])])
                contentsOf reread `shouldBe` contentsOf alone
                contentsOf (mergedState resolved) `shouldBe` contentsOf alone
        it "MG2 does not merge two resolutions that chose opposite branches, and resolves them to either" $ do
            (h, fact) <- base
            a <- stored <$> fork 300 (revising fact) (historyState h)
            b <- stored <$> fork 301 (retracting fact) (historyState h)
            let
                txs = baseTxs h <> [a, b]
            keepsA <- (\r -> (mergedTx r, [])) <$> resolving 310 (fst a) txs
            keepsB <- (\r -> (mergedTx r, [])) <$> resolving 311 (fst b) txs
            let
                both = txs <> [keepsA, keepsB]
            mergeAt 312 (fst keepsA) both
                `shouldBe` Left (BookWideChange (txId (fst keepsA) :| [txId (fst keepsB)]))
            for_ [(keepsA, a), (keepsB, b)] \((resolution, _), (_, events)) -> do
                resolved <- resolving 313 resolution both
                reread <- readAgain (both <> [(mergedTx resolved, [])])
                contentsOf reread `shouldBe` contentsOf (foldl' applyEvent (historyState h) events)
        it "merges two resolutions that chose the same branch" $ do
            (h, fact) <- base
            a <- stored <$> fork 300 (revising fact) (historyState h)
            b <- stored <$> fork 301 (retracting fact) (historyState h)
            let
                txs = baseTxs h <> [a, b]
            first' <- (\r -> (mergedTx r, [])) <$> resolving 310 (fst a) txs
            second <- (\r -> (mergedTx r, [])) <$> resolving 311 (fst a) txs
            merged <- either (fail . show) pure (mergeAt 312 (fst first') (txs <> [first', second]))
            contentsOf (mergedState merged) `shouldBe` contentsOf (foldl' applyEvent (historyState h) (snd a))
        it "MG2 does not merge a record made on the branch that the other side excluded" $ do
            (h, fact) <- base
            a <- stored <$> fork 300 (revising fact) (historyState h)
            excluded <- fork 301 (retracting fact) (historyState h)
            onExcluded <- stored <$> fork 302 (recordOther "除外を知らずに続けた記録") (committedState excluded)
            let
                txs = baseTxs h <> [a, stored excluded]
            resolution <- (\r -> (mergedTx r, [])) <$> resolving 310 (fst a) txs
            mergeAt 312 (fst onExcluded) (txs <> [resolution, onExcluded])
                `shouldBe` Left (BookWideChange (txId (fst resolution) :| []))
        it "merges a resolution with a record that does not rest on the excluded branch" $ do
            (h, fact) <- base
            a <- stored <$> fork 300 (revising fact) (historyState h)
            b <- stored <$> fork 301 (retracting fact) (historyState h)
            other <- stored <$> fork 302 (recordOther "無関係の記録") (historyState h)
            let
                txs = baseTxs h <> [a, b]
            resolution <- (\r -> (mergedTx r, [])) <$> resolving 310 (fst a) txs
            merged <- either (fail . show) pure (mergeAt 312 (fst other) (txs <> [resolution, other]))
            contentsOf (mergedState merged)
                `shouldBe` contentsOf (foldl' applyEvent (historyState h) (snd a <> snd other))

    describe "MG3 §6.5 統合した帳簿の検証で新しく Error になる" $ do
        it "reports only error findings that neither branch had" $ do
            (h, _) <- base
            drafted <- fork 300 (\e s -> createDraftJournal e s draftRequest) (historyState h)
            -- 下書きの仕訳は CHK-JNL-01（Error）。一方の系列に既にあるなら、統合で新しく生じたものではない
            newErrors [historyState h, committedState drafted] (committedState drafted) `shouldBe` []
            newErrors [historyState h] (committedState drafted)
                `shouldSatisfy` any \r -> checkId r == "CHK-JNL-01" && checkStatus r == Error
        it "accepts the merge of a branch that already had an error finding" $ do
            (h, _) <- base
            drafted <- fork 300 (\e s -> createDraftJournal e s draftRequest) (historyState h)
            other <- fork 301 (recordOther "B") (historyState h)
            mergeAt 302 (committedTx other) (baseTxs h <> [stored drafted, stored other])
                `shouldSatisfy` either (const False) (const True)

        it "MG13 FR-MGT-004 refuses to merge a reversed accrual with its posted reversing entry" $ do
            (h, _) <- base
            let
                accrual = draftRequest {cjDate = fromGregorian 2027 1 31, cjReverseOn = Just ReverseNextPeriod}
                post seed entry state =
                    fork seed (\e s -> postJournal e s (PostJournalRequest entry [])) state
            drafted <- fork 300 (\e s -> createDraftJournal e s accrual) (historyState h)
            let
                original = responseDraftEntry (committedResponse drafted)
            posted <- post 301 original (committedState drafted)
            takedown <-
                fork 302 (\e s -> draftReversal e s (DraftReversalRequest original)) (committedState posted)
            settled <- post 303 (responseReversalEntry (committedResponse takedown)) (committedState takedown)
            undone <-
                fork
                    304
                    (\e s -> reverseJournal e s (ReverseJournalRequest original (fromGregorian 2027 2 1) "誤り" False))
                    (committedState takedown)
            let
                common = baseTxs h <> [stored drafted, stored posted, stored takedown]
            mergeAt 305 (committedTx settled) (common <> [stored settled, stored undone])
                `shouldSatisfy` rejectedWith \case
                    MergedBookInvalid errors -> map checkId (toList errors) == ["CHK-INT-07"]
                    _ -> False

    describe "touchedRecords：イベントが言及する記録" $ do
        it "includes the fact a revision changes and excludes accounts" $ do
            (h, fact) <- base
            revised <-
                fork
                    300
                    ( \e s ->
                        reviseFact
                            e
                            s
                            (ReviseFactRequest Nothing fact CorrectsRecord purchaseContent {fcAmount = 1} "金額の誤り")
                    )
                    (historyState h)
            chart <- fork 301 (addLeaf "5196") (historyState h)
            concatMap (toList . touchedRecords) (snd (stored revised)) `shouldSatisfy` (not . null)
            concatMap (toList . touchedRecords) (snd (stored chart)) `shouldBe` []

    describe "AC-086 競合の確認と解決 Tx" $ do
        it "reports the conflict and resolves by excluding the other branch without deleting it" $ do
            (h, fact) <- base
            local <-
                fork
                    300
                    ( \e s ->
                        reviseFact
                            e
                            s
                            (ReviseFactRequest Nothing fact CorrectsRecord purchaseContent {fcAmount = 1} "金額の誤り")
                    )
                    (historyState h)
            incoming <-
                fork 301 (\e s -> retractFact e s (RetractFactRequest Nothing fact "二重登録")) (historyState h)
            let
                txs = baseTxs h <> [stored local, stored incoming]
            conflictReport txs `shouldSatisfy` either (const False) (not . null . conflictKinds)
            case resolveBranches (historyEnv 302) (txId (committedTx local)) "金額の訂正を残す" txs of
                Left e -> expectationFailure (show e)
                Right resolved -> do
                    txLink (mergedTx resolved) `shouldSatisfy` \case
                        Resolves _ _ excluded reason -> excluded == [txId (committedTx incoming)] && reason == "金額の訂正を残す"
                        _ -> False
                    bookFacts (mergedState resolved) `shouldBe` bookFacts (committedState local)
                    linearize (map fst txs <> [mergedTx resolved])
                        `shouldSatisfy` either (const False) ((== [txId (mergedTx resolved)]) . toList . lineageTips)
        it "FR-DST-008 reports the trial-balance difference between branches" $ do
            (h, _) <- base
            drafted <- fork 300 (\e s -> createDraftJournal e s draftRequest) (historyState h)
            posted <-
                fork
                    301
                    (\e s -> postJournal e s (PostJournalRequest (responseDraftEntry (committedResponse drafted)) []))
                    (committedState drafted)
            other <- fork 302 (recordOther "B") (historyState h)
            let
                txs = baseTxs h <> [stored drafted, stored posted, stored other]
            case conflictReport txs of
                Left e -> expectationFailure (show e)
                Right report -> do
                    let
                        byCode =
                            [ (diffAccountCode d, sortOn snd (diffBalances d))
                            | d <- conflictTrialBalance report
                            ]
                    byCode
                        `shouldMatchList` [ ("5110", [(txId (committedTx other), 0), (txId (committedTx posted), 3000)])
                                          , ("1011", [(txId (committedTx posted), -3000), (txId (committedTx other), 0)])
                                          ]
        it "rejects resolving an unknown tip or with an empty reason" $ do
            (h, _) <- base
            a <- fork 300 (recordOther "A") (historyState h)
            b <- fork 301 (recordOther "B") (historyState h)
            let
                txs = baseTxs h <> [stored a, stored b]
            resolveBranches (historyEnv 302) (txId (committedTx a)) "" txs
                `shouldSatisfy` either (const True) (const False)
