{- | 説明系読み取りモデル：会計グラフ・由来・不足の明示（設計書 6.13、FR-TRC-*・FR-GRP-*）。

答えだけでなく根拠（関係の意味・金額・適用日・理由・記録 Tx・終了 Tx）を検証し、
辿れない部分が不足として明示されること、過去時点の関係を現在と混同しないことを検証する。
-}
module Query.TraceabilitySpec (spec) where

import Data.Foldable (for_, toList)
import Data.Function (on)
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.List (sort)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (isJust, listToMaybe, mapMaybe)
import Data.Time.Calendar (fromGregorian)
import Data.Time.Clock (UTCTime (..))
import Data.UUID.Types (fromWords)
import Test.Hspec
import Test.QuickCheck

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Application.Command.Book.CreateBook (createBook)
import Application.Command.Clearing.RecordClearing (recordClearing)
import Application.Command.Transaction.RecordTransaction (recordTransaction)
import Application.Port.Clearing.RecordClearing
    ( AllocationRequest (..)
    , ClearingRequest (..)
    )
import Application.Port.Resolve.Reference (resolveEntry)
import Application.Port.Transaction.RecordTransaction (RecordTransactionResponse (..))
import Domain.Book
    ( BookState
    , TxHeader (..)
    , applyEvent
    , bookAssessments
    , bookAssets
    , bookChart
    , bookClearing
    , bookClosings
    , bookCounterparties
    , bookDecisions
    , bookEvidence
    , bookFacts
    , bookIngestion
    , bookJournalTemplates
    , bookLedger
    , bookOffices
    , bookPolicies
    , bookReconciliation
    , bookReports
    , bookStorage
    , emptyBookState
    )
import Domain.Clearing (AllocationInput (..), ClearingInput (..), createClearing)
import Domain.Event (DomainEvent (..))
import Domain.Ledger.Journal
    ( DraftInput (..)
    , EntryId
    , EntryKind (..)
    , JournalEvent (..)
    , LineId (..)
    , Origin (..)
    , createDraftEntry
    , entryId
    , findPostedEntries
    )
import Domain.Shared.Actor (declaredUser)
import Domain.Shared.Digest (sha256Text)
import Domain.Shared.Id (Id (..))
import Domain.Shared.Money (Currency (JPY), Money (..), mkPositive)
import Domain.Shared.Ref (EntityRef (..))
import Query.Traceability
import Support.AppFixtures (createRequest, payment, purchase)
import Support.Fixtures (expectJust, expectRight, lastOf)
import Support.History (History (..), Recorded, closingHistory, commit, recording, richHistory)

import Domain.Asset qualified as Asset
import Domain.Clearing qualified as Clearing
import Domain.Evidence qualified as Evidence
import Domain.Ingestion qualified as Ingestion
import Domain.Reporting qualified as Report
import Domain.Storage qualified as Storage
import Support.Fixtures qualified as Fixtures


fst3 :: (a, b, c) -> a
fst3 (a, _, _) = a


-- | 購入（未払金 100,000）→ 一部支払（60,000）→ 消込（60,000）の履歴。
scenario :: IO (History, EntryId, EntryId)
scenario = do
    boughtRef <- newRef
    paidRef <- newRef
    history <- recording \r -> do
        _ <- commit r "create book" \e s -> createBook e s createRequest
        bought <- commit r "purchase" \e s -> recordTransaction e s purchase
        paid <- commit r "payment" \e s -> recordTransaction e s payment
        writeRef boughtRef (responseEntry bought)
        writeRef paidRef (responseEntry paid)
        _ <-
            commit r "clearing" \e s ->
                recordClearing
                    e
                    s
                    ClearingRequest {
                        crAccount = "2012"
                        , crDate = fromGregorian 2027 2 28
                        , crAllocations =
                            [AllocationRequest (responseEntry bought <> "/2") (responseEntry paid <> "/1") 60000]
                        , crMemo = Nothing
                        }
        pure ()
    boughtText <- readRef boughtRef
    paidText <- readRef paidRef
    case ( resolveEntry (bookLedger (historyState history)) boughtText
         , resolveEntry (bookLedger (historyState history)) paidText
         ) of
        (Right bought, Right paid) -> pure (history, bought, paid)
        _ -> fail "scenario entries do not resolve"
    where
        newRef = do
            ref <- newIORef ""
            pure ref
        writeRef = writeIORef
        readRef = readIORef


projectionOf :: History -> IO TraceProjection
projectionOf history =
    case projectTrace [(header, toList events) | (header, events) <- historyTxs history] of
        Right projection -> pure projection
        Left err -> fail ("projection failed: " <> show err)


treeNodes :: TraceTree -> [NodeRef]
treeNodes = \case
    TraceNode summary children -> summaryRef summary : concatMap (treeNodes . snd) children
    SeenAbove ref -> [ref]
    Truncated _ -> []


seenAbove :: TraceTree -> [NodeRef]
seenAbove = \case
    TraceNode _ children -> concatMap (seenAbove . snd) children
    SeenAbove ref -> [ref]
    Truncated _ -> []


truncated :: TraceTree -> [Int]
truncated = \case
    TraceNode _ children -> concatMap (truncated . snd) children
    SeenAbove _ -> []
    Truncated n -> [n]


-- | 二つの状態で、その部分が同じか。
samePart :: Part -> BookState -> BookState -> Bool
samePart = \case
    PartEvidence -> (==) `on` bookEvidence
    PartIngestion -> (==) `on` bookIngestion
    PartFacts -> (==) `on` bookFacts
    PartPolicies -> (==) `on` bookPolicies
    PartDecisions -> (==) `on` bookDecisions
    PartLedger -> (==) `on` bookLedger
    PartClearing -> (==) `on` bookClearing
    PartReconciliation -> (==) `on` bookReconciliation
    PartReports -> (==) `on` bookReports
    PartClosings -> (==) `on` bookClosings
    PartAssets -> (==) `on` bookAssets
    PartAssessments -> (==) `on` bookAssessments
    PartChart -> (==) `on` bookChart
    PartOffices -> (==) `on` bookOffices
    PartCounterparties -> (==) `on` bookCounterparties
    PartTemplates -> (==) `on` bookJournalTemplates


{- | 記録した履歴のイベントから作る、ランダムな履歴：イベントの一部を落とし、半分は順を保ち、半分は並べ替えて、
同じ Tx の並び（ヘッダ）に配り直す（空の Tx もできる）。'applyEvent' は検証しないので、どの並びでも状態になる
（組にした後で明細が現れるような、記録では起きない順も試す）。
-}
shuffledHistory :: [Recorded] -> Gen [(TxHeader, [DomainEvent])]
shuffledHistory recorded = do
    let
        headers = map fst recorded
        events = concatMap (toList . snd) recorded
    chosen <- sublistOf events
    kept <- oneof [pure chosen, shuffle chosen]
    slots <- sort <$> vectorOf (length kept) (choose (0, length headers - 1))
    pure [(h, [e | (slot, e) <- zip slots kept, slot == i]) | (i, h) <- zip [0 ..] headers]


-- | 識別子で範囲を絞って作り直すもののうち、記録の後に別のイベントが変えるもの（'followUps'）。
data Followed
    = FollowedEvidence
    | FollowedLink
    | FollowedObservation
    | FollowedClearing
    | FollowedReport
    | FollowedResource
    deriving stock (Bounded, Enum, Eq, Ord, Show)


followedKind :: DomainEvent -> Maybe Followed
followedKind = \case
    EvidenceEvent (Evidence.EvidenceAcquired _) -> Just FollowedEvidence
    EvidenceEvent (Evidence.EvidenceLinked _) -> Just FollowedLink
    IngestionEvent (Ingestion.StatementImported _ (_ : _)) -> Just FollowedObservation
    ClearingEvent (Clearing.ClearingRecorded _) -> Just FollowedClearing
    ReportEvent (Report.ReportFinalized _) -> Just FollowedReport
    AssetEvent (Asset.ResourceRegistered _) -> Just FollowedResource
    _ -> Nothing


{- | 記録したものを後から変えるイベント。射影は検証しないので、業務上は続かない組（差し替えの後の取下げなど）も混ぜる。
もとの履歴だけでは、変わったものを作り直さない誤りを見つけられない。
-}
followUps :: DomainEvent -> [DomainEvent]
followUps = \case
    EvidenceEvent (Evidence.EvidenceAcquired e) ->
        map
            EvidenceEvent
            [ Evidence.EvidenceSuperseded (Evidence.evidenceId e) (Id (fromWords 9 9 9 9)) changed
            , Evidence.EvidenceWithdrawn (Evidence.evidenceId e) changed
            ]
    EvidenceEvent (Evidence.EvidenceLinked link) -> [EvidenceEvent (Evidence.EvidenceUnlinked (Evidence.linkId link) changed)]
    IngestionEvent (Ingestion.StatementImported _ observations) ->
        concat
            [ map
                IngestionEvent
                [ Ingestion.ObservationMarkedDuplicate i (Id (fromWords 9 9 9 8)) changed
                , Ingestion.ObservationIdentified i (Id (fromWords 9 9 9 7)) (declaredUser "owner") changed
                , Ingestion.ObservationUnresolved i changed
                ]
            | i <- map Ingestion.observationId observations
            ]
    ClearingEvent (Clearing.ClearingRecorded c) -> [ClearingEvent (Clearing.ClearingCancelled (Clearing.clearingId c) changed)]
    _ -> []
    where
        changed = Fixtures.reason "後からの変更"


-- | 最後の Tx に 'followUps' を足す（'shuffledHistory' が Tx に散らす）。
withFollowUps :: [Recorded] -> [Recorded]
withFollowUps recorded = case reverse recorded of
    (header, events) : earlier -> reverse ((header, foldl' snoc events more) : earlier)
    [] -> []
    where
        more = concatMap followUps (concatMap (toList . snd) recorded)
        snoc (e :| es) x = e :| (es <> [x])


-- | 履歴を順に適用した、Tx ごとの状態（最初は空の状態）。
statesOf :: [(TxHeader, [DomainEvent])] -> [BookState]
statesOf = scanl (\s (_, es) -> foldl' applyEvent s es) emptyBookState


isReconciliationEvent :: DomainEvent -> Bool
isReconciliationEvent = \case
    ReconciliationEvent _ -> True
    _ -> False


spec :: Spec
spec = do
    describe "FR-TRC-002 FR-TRC-003 関係の導出：意味・金額・適用日・記録 Tx を持つ" $ do
        it "derives DerivedFrom, Recognizes, AppliesPolicy, Allocates and Clears with amounts" $ do
            (history, bought, paid) <- scenario
            projection <- projectionOf history
            let
                edges = projectionEdges projection
                relations = Set.fromList (map edgeRelation edges)
            relations
                `shouldSatisfy` \rs ->
                    all
                        (`Set.member` rs)
                        [DerivedFrom, Recognizes, AppliesPolicy, Allocates, Clears, BelongsTo, PostsTo]
            let
                allocates = [e | e <- edges, edgeRelation e == Allocates]
            map edgeAmount allocates `shouldBe` [Just (Money JPY 60000)]
            map edgeEffectiveOn allocates `shouldBe` [Just (fromGregorian 2027 2 28)]
            map edgeFrom allocates `shouldBe` [EntityNode (RefLine (LineId paid 1))]
            map edgeTo allocates `shouldBe` [EntityNode (RefLine (LineId bought 2))]
            -- 記録 Tx が付く（FR-TRC-005・FR-TRC-010）。消込の Tx は最後の Tx
            (clearingTx, _) <- lastOf "the history" (historyTxs history)
            map (fmap txRefId . edgeRecordedIn) allocates
                `shouldBe` [Just (txId clearingTx)]
            all (isJust . edgeRecordedIn) edges `shouldBe` True

        it "every node summary carries its kind, status and recording Tx" $ do
            (history, bought, _) <- scenario
            projection <- projectionOf history
            summary <- maybe (fail "no summary") pure (nodeSummary projection (EntityNode (RefJournal bought)))
            summaryKind summary `shouldBe` JournalNode
            summaryStatus summary `shouldBe` NodePosted
            summaryAmount summary `shouldBe` Just (Money JPY 100000)
            summaryDate summary `shouldBe` Just (fromGregorian 2027 2 10)
            summaryRecordedIn summary `shouldSatisfy` isJust

    describe "FR-GRP-003 FR-GRP-004 起点と探索方向" $ do
        it "AC-022 AC-023 AC-027 upstream from a journal reaches its decision, fact and policy" $ do
            (history, bought, _) <- scenario
            projection <- projectionOf history
            tree <-
                either (fail . show) pure $
                    explore
                        (defaultGraphQuery (EntityNode (RefJournal bought))) {graphDirection = Upstream}
                        projection
            let
                kinds = map summaryKind [s | TraceNode s _ <- flatten tree]
            kinds `shouldSatisfy` \ks -> all (`elem` ks) [DecisionNode, FactNode, PolicyNode]

        it "downstream from a fact reaches the journal and the clearing" $ do
            (history, bought, _) <- scenario
            projection <- projectionOf history
            factRef <- case [edgeTo e | e <- projectionEdges projection, edgeRelation e == Recognizes] of
                ref : _ -> pure ref
                [] -> fail "no Recognizes edge"
            tree <-
                either (fail . show) pure $
                    explore (defaultGraphQuery factRef) {graphDirection = Downstream, graphDepth = 6} projection
            treeNodes tree `shouldSatisfy` elem (EntityNode (RefJournal bought))
            map summaryKind [s | TraceNode s _ <- flatten tree] `shouldSatisfy` elem ClearingNode

        it "FR-TRC-011 shows a shared policy or account but does not walk through it to unrelated records" $ do
            history <- richHistory
            projection <- projectionOf history
            let
                entries = [entryId e | e <- findPostedEntries (bookLedger (historyState history))]
                masters = [PolicyNode, AccountNode, SubaccountNode, CounterpartyNode, OfficeNode, TemplateNode]
                -- 起点以外の共有のマスタの節点と、その子の数
                expandedMasters = \case
                    TraceNode _ children -> concatMap (masterChildren . snd) children
                    _ -> []
                masterChildren = \case
                    node@(TraceNode summary children)
                        | summaryKind summary `elem` masters ->
                            (summaryKind summary, length children) : expandedMasters node
                        | otherwise -> expandedMasters node
                    _ -> []
                trees =
                    [ tree
                    | entry <- entries
                    , Right tree <- [explore (defaultGraphQuery (EntityNode (RefJournal entry))) projection]
                    ]
                reachedMasters = concatMap expandedMasters trees
            trees `shouldSatisfy` (not . null)
            -- 方針と科目は示される（空の集合で成功しない）
            map fst reachedMasters `shouldSatisfy` \kinds -> PolicyNode `elem` kinds && AccountNode `elem` kinds
            [kind | (kind, n) <- reachedMasters, n > 0] `shouldBe` []
        it "a shared master as the root is walked, so the records that use it can be found" $ do
            history <- richHistory
            projection <- projectionOf history
            policy <-
                case [edgeTo e | e <- projectionEdges projection, edgeRelation e == AppliesPolicy] of
                    ref : _ -> pure ref
                    [] -> fail "no AppliesPolicy edge"
            tree <- either (fail . show) pure (explore (defaultGraphQuery policy) projection)
            map summaryKind [s | TraceNode s _ <- flatten tree] `shouldSatisfy` elem DecisionNode

        it "evidence reaches accounting downstream (FR-TRC-024) in the rich history" $ do
            history <- richHistory
            projection <- projectionOf history
            let
                evidenced = [e | e <- projectionEdges projection, edgeRelation e == EvidencedBy]
            evidenced `shouldSatisfy` (not . null)
            -- 関連付けの解除は理由と終了 Tx を残す（FR-TRC-005）
            [e | e <- evidenced, not (isActiveEdge e)]
                `shouldSatisfy` all (\e -> isJust (edgeEndedReason e) && isJust (edgeEndedIn e))

    describe "12.4 NFR-PRF-006 Tx が変えた部分だけから作る射影" $ do
        it "equals the projection that rebuilds every relation and node at every transaction" $ do
            (scenarioHistory, _, _) <- scenario
            histories <- sequenceA [pure scenarioHistory, richHistory, closingHistory]
            for_ histories \history -> do
                let
                    txs = [(header, toList events) | (header, events) <- historyTxs history]
                incremental <- either (fail . show) pure (projectTrace txs)
                full <- either (fail . show) pure (projectTraceFull txs)
                -- 比べるものがあること（空どうしの一致にしない）
                projectionEdges full `shouldSatisfy` (not . null)
                Map.size (projectionNodes full) `shouldSatisfy` (> 0)
                projectionEdges incremental `shouldBe` projectionEdges full
                projectionNodes incremental `shouldBe` projectionNodes full
                incremental `shouldBe` full

    describe "13.18 FR-TRC-005 関係の記録 Tx と終了 Tx"
        $ it
            "stamps each relation with the first Tx that has it and the first Tx that ended it, however often it is recorded again"
        $ do
            histories <- traverse (fmap historyTxs) [richHistory, closingHistory]
            for_ histories \recorded -> do
                let
                    txs = map (fmap toList) recorded
                    identity e = (edgeRelation e, edgeFrom e, edgeTo e, edgeAmount e, edgeEffectiveOn e)
                    -- 定義：各 Tx の時点の状態だけから作った関係を、記録した順に見る
                    states = drop 1 (scanl (foldl' applyEvent) emptyBookState (map snd txs))
                    seen =
                        Map.fromListWith
                            (flip (<>))
                            [ (identity e, [(txId header, edgeActive e)])
                            | ((header, _), state) <- zip txs states
                            , e <- projectionEdges (projectTraceState state)
                            ]
                    endedAfter = \case
                        (_, True) : later -> listToMaybe [i | (i, False) <- later]
                        _ -> Nothing
                    expected = Map.map (\times -> (fst <$> listToMaybe times, endedAfter times)) seen
                projection <- expectRight "the projection" (projectTrace txs)
                let
                    stamped =
                        Map.fromList
                            [ (identity e, (txRefId <$> edgeRecordedIn e, txRefId <$> edgeEndedIn e))
                            | e <- projectionEdges projection
                            ]
                stamped `shouldBe` expected
                Map.size (Map.filter ((> 1) . length) seen) `shouldSatisfy` (> 0)

    describe "12.4 差分の射影の宣言：グループが読む部分・イベントが変える部分" $ do
        recorded <- runIO (traverse (fmap historyTxs) [fmap fst3 scenario, richHistory, closingHistory])
        let
            histories = map withFollowUps recorded
        let
            pool = concat histories
        it "the fixtures change reconciliations (so the checks below cover the reconciliation group)" $
            any isReconciliationEvent (concatMap (toList . snd) pool) `shouldBe` True
        it "the fixtures change every kind of record that is rebuilt by its ID" $ do
            let
                kinds = Set.fromList (mapMaybe followedKind (concatMap (toList . snd) pool))
            kinds `shouldBe` Set.fromList [minBound .. maxBound]
        it "a group gives the same relations and nodes on two states whose declared parts are equal" $
            checkCoverage $
                forAll (elements histories >>= shuffledHistory) $
                    \txs ->
                        let
                            -- イベント 1 件ごとの前後の状態（Tx ごとにまとめると、宣言の漏れが同じ Tx の別の変更に隠れる）
                            states = scanl applyEvent emptyBookState (concatMap snd txs)
                            pairs = zip states (drop 1 states)
                            groupsAgree earlier later =
                                and
                                    [ edges == edges'
                                    | ((parts, edges), (_, edges')) <- zip (edgeGroupsOf earlier) (edgeGroupsOf later)
                                    , all (\p -> samePart p earlier later) parts
                                    ]
                                    && and
                                        [ nodes == nodes'
                                        | ((parts, nodes), (_, nodes')) <- zip (nodeGroupsOf earlier) (nodeGroupsOf later)
                                        , all (\p -> samePart p earlier later) parts
                                        ]
                            -- 宣言した部分が同じで、ほかの部分が違う組がある（含意が空虚でない）
                            informative =
                                or
                                    [ any (\p -> not (samePart p earlier later)) [minBound .. maxBound]
                                        && any (\(parts, _) -> all (\p -> samePart p earlier later) parts) (edgeGroupsOf earlier)
                                    | (earlier, later) <- pairs
                                    ]
                        in
                            cover 50 informative "some group kept its parts while others changed" $
                                all (uncurry groupsAgree) pairs
        it "an event changes only the parts it declares" $
            checkCoverage $
                forAll (elements histories >>= shuffledHistory) $
                    \txs ->
                        let
                            steps =
                                [ step
                                | (start, (_, events)) <- zip (statesOf txs) txs
                                , step <- zip (scanl applyEvent start events) events
                                ]
                            unchanged (state, event) =
                                and
                                    [ samePart p state (applyEvent state event)
                                    | p <- [minBound .. maxBound]
                                    , p `notElem` toList (partsChangedBy event)
                                    ]
                        in
                            cover 80 (not (null steps)) "some events" $
                                all unchanged steps
        it
            "an event of a context that no group reads rebuilds nothing (storage, legal retention, contracts)"
            $ do
                let
                    unread =
                        [ event
                        | event <- concatMap (toList . snd) pool
                        , case event of
                            StorageEvent _ -> True
                            PreservationEvent _ -> True
                            ContractEvent _ -> True
                            _ -> False
                        ]
                length unread `shouldSatisfy` (> 0)
                Set.unions (map partsChangedBy unread) `shouldBe` Set.empty
        it "the incremental projection equals the full one on random event sequences" $
            checkCoverage $
                withNumTests 200 $
                    forAll (elements histories >>= shuffledHistory) $
                        \txs ->
                            let
                                events = concatMap snd txs
                            in
                                cover 15 (any isReconciliationEvent events) "with reconciliations"
                                    $ cover 30 (length events < length (concatMap (toList . snd) pool) `div` 2) "most events dropped"
                                    $ projectTrace txs === projectTraceFull txs

    describe "FR-GRP-007 FR-GRP-009 多対多と省略の明示" $ do
        it "a node reached by two paths is shown once and then as SeenAbove (AC-029)" $ do
            (history, bought, _) <- scenario
            projection <- projectionOf history
            tree <-
                either (fail . show) pure $
                    explore (defaultGraphQuery (EntityNode (RefJournal bought))) {graphDepth = 4} projection
            seenAbove tree `shouldSatisfy` (not . null)

        it "relations beyond the per-node limit are truncated with their count" $ do
            (history, bought, _) <- scenario
            projection <- projectionOf history
            tree <-
                either (fail . show) pure $
                    explore
                        (defaultGraphQuery (EntityNode (RefJournal bought))) {graphLimitPerNode = 1}
                        projection
            truncated tree `shouldSatisfy` any (> 0)

        it "depth zero returns only the root" $ do
            (history, bought, _) <- scenario
            projection <- projectionOf history
            tree <-
                either (fail . show) pure $
                    explore (defaultGraphQuery (EntityNode (RefJournal bought))) {graphDepth = 0} projection
            treeNodes tree `shouldBe` [EntityNode (RefJournal bought)]

    describe "FR-GRP-008 探索範囲の指定" $ do
        it "filters by relation kind" $ do
            (history, bought, _) <- scenario
            projection <- projectionOf history
            tree <-
                either (fail . show) pure $
                    explore
                        (defaultGraphQuery (EntityNode (RefLine (LineId bought 2)))) {
                            graphRelations = Just (Set.singleton BelongsTo)
                            }
                        projection
            map edgeRelation (concatMap (map fst . childrenOf) (flatten tree))
                `shouldSatisfy` all (== BelongsTo)

        it "filters by entity kind" $ do
            (history, bought, _) <- scenario
            projection <- projectionOf history
            tree <-
                either (fail . show) pure $
                    explore
                        (defaultGraphQuery (EntityNode (RefJournal bought))) {
                            graphEntityKinds = Just (Set.singleton DecisionNode)
                            , graphDirection = Upstream
                            }
                        projection
            map summaryKind [s | TraceNode s _ <- flatten tree]
                `shouldSatisfy` all (`elem` [JournalNode, DecisionNode])

    describe "FR-GRP-010 過去時点の関係" $ do
        it "a clearing recorded later is not shown at an earlier Tx, while that Tx's own edges are" $ do
            (history, bought, _) <- scenario
            projection <- projectionOf history
            purchaseTx <- txId . fst <$> expectJust "the second Tx" (listToMaybe (drop 1 (historyTxs history)))
            tree <-
                either (fail . show) pure $
                    explore
                        (defaultGraphQuery (EntityNode (RefLine (LineId bought 2)))) {
                            graphDepth = 4
                            , graphAsOf = RecordedTx purchaseTx
                            }
                        projection
            let
                shownKinds = map summaryKind [s | TraceNode s _ <- flatten tree]
            shownKinds `shouldSatisfy` notElem ClearingNode
            -- その Tx で記録した関係（明細の所属）は示す
            shownKinds `shouldSatisfy` elem JournalNode

        it "a clearing applied later is not shown as of an earlier accounting day" $ do
            (history, bought, _) <- scenario
            projection <- projectionOf history
            tree <-
                either (fail . show) pure $
                    explore
                        (defaultGraphQuery (EntityNode (RefLine (LineId bought 2)))) {
                            graphDepth = 4
                            , graphAsOf = AccountingDay (fromGregorian 2027 2 27)
                            }
                        projection
            map summaryKind [s | TraceNode s _ <- flatten tree] `shouldSatisfy` notElem ClearingNode

    describe "FR-TRC-025 由来と不足の明示（AC-030）" $ do
        it "provenance walks journal, decision and fact, and names the missing evidence" $ do
            (history, bought, _) <- scenario
            projection <- projectionOf history
            let
                result = provenance projection (EntityNode (RefJournal bought))
            map nodeKindOf (provenancePath result) `shouldBe` [JournalNode, DecisionNode, FactNode]
            provenanceGaps result `shouldSatisfy` elem EvidenceMissing

        it "FR-TRC-025 ST4 names what the checks of the original last found" $ do
            state <- historyState <$> richHistory
            evidence <- expectJust "evidence" (listToMaybe (Evidence.findAllEvidence (bookEvidence state)))
            let
                place = Fixtures.mkId 901
                at = UTCTime (fromGregorian 2027 4 1) 0
                input =
                    Storage.LocationInput
                        (Evidence.evidenceId evidence)
                        (Evidence.artifactId (Evidence.originalArtifact evidence))
                        (Fixtures.mkId 902)
                        (Storage.SealedLocator "")
                        "owner"
                        1
                unplaced =
                    foldl'
                        applyEvent
                        state
                        [ StorageEvent (Storage.LocationRemoved (Storage.locationId l) Fixtures.why)
                        | l <- Storage.findActiveLocationsOf (Evidence.evidenceId evidence) (bookStorage state)
                        ]
                placed = applyEvent unplaced (StorageEvent (Storage.LocationRegistered place input at))
                expected = Evidence.contentHash evidence
                gapsAfter found =
                    maybe [] summaryGaps
                        . (`nodeSummary` EntityNode (RefEvidence (Evidence.evidenceId evidence)))
                        . projectTraceState
                        $ applyEvent
                            placed
                            ( StorageEvent
                                ( Storage.EvidenceVerified
                                    (Storage.checkContent (Fixtures.mkId 903) place at (declaredUser "owner") expected found)
                                )
                            )
            gapsAfter (Right expected) `shouldBe` [TxUnknown]
            gapsAfter (Right (sha256Text "別の内容")) `shouldSatisfy` elem EvidenceFileAltered
            gapsAfter (Left (Storage.Failed Storage.ObjectNotFound)) `shouldSatisfy` elem EvidenceFileMissing
            gapsAfter (Left (Storage.Failed Storage.StorageUnreachable)) `shouldSatisfy` elem EvidenceNotChecked

        it "a projection from state alone names the unknown recording Tx as a gap" $ do
            (history, bought, _) <- scenario
            let
                projection = projectTraceState (historyState history)
                result = provenance projection (EntityNode (RefJournal bought))
            provenanceGaps result `shouldSatisfy` elem TxUnknown
            all (isJust . edgeRecordedIn) (projectionEdges projection) `shouldBe` False

    describe "FR-TRC-006 FR-TRC-007 参照の完全性と循環の検出" $ do
        it "reports a dangling reference instead of hiding it" $ do
            let
                unknownDecision = Id (fromWords 0 0 0 4242)
                entryId' = Id (fromWords 0 0 0 4243)
            draft <-
                expectRight
                    "draft"
                    ( createDraftEntry
                        entryId'
                        DraftInput {
                            diKind = Regular
                            , diDate = fromGregorian 2027 2 10
                            , diDescription = "dangling"
                            , diLines = []
                            , diOrigin = FromDecisions (unknownDecision :| [])
                            , diPostingKey = Nothing
                            , diReversal = Nothing
                            }
                    )
            let
                state = applyEvent emptyBookState (JournalEvent (JournalDrafted draft))
                projection = projectTraceState state
            traceProblems projection
                `shouldSatisfy` any \case
                    DanglingReference _ -> True
                    _ -> False
            summary <-
                maybe (fail "no summary") pure (nodeSummary projection (EntityNode (RefDecision unknownDecision)))
            summaryStatus summary `shouldBe` NodeMissing
            summaryGaps summary
                `shouldSatisfy` elem (DanglingReferenceGap (EntityNode (RefDecision unknownDecision)))

        it "reports a cycle in Allocates" $ do
            let
                lineA = LineId (Id (fromWords 0 0 0 11)) 1
                lineB = LineId (Id (fromWords 0 0 0 12)) 1
            amount <- expectRight "amount" (mkPositive (Money JPY 100))
            clearing <-
                expectRight
                    "clearing"
                    ( createClearing
                        (Id (fromWords 0 0 0 13))
                        Nothing
                        ClearingInput {
                            ciAccount = Id (fromWords 0 0 0 14)
                            , ciAppliedOn = fromGregorian 2027 2 28
                            , ciAllocations =
                                [ AllocationInput lineA lineB amount
                                , AllocationInput lineB lineA amount
                                ]
                            , ciMemo = Nothing
                            }
                    )
            let
                state = applyEvent emptyBookState (ClearingEvent (Clearing.ClearingRecorded clearing))
            traceProblems (projectTraceState state)
                `shouldSatisfy` any \case
                    CyclicRelation Allocates _ -> True
                    _ -> False

        it "the rich history has no self-reference or forbidden cycle" $ do
            history <- richHistory
            projection <- projectionOf history
            traceProblems projection
                `shouldSatisfy` all \case
                    DanglingReference _ -> True
                    _ -> False

    describe "異常系：問い合わせと履歴の検証" $ do
        it "rejects an unknown root" $ do
            (history, _, _) <- scenario
            projection <- projectionOf history
            explore (defaultGraphQuery (EntityNode (RefJournal (Id (fromWords 9 9 9 9))))) projection
                `shouldSatisfy` \case
                    Left (UnknownNode _) -> True
                    _ -> False

        it "rejects a negative depth and a non-positive limit" $ do
            (history, bought, _) <- scenario
            projection <- projectionOf history
            explore (defaultGraphQuery (EntityNode (RefJournal bought))) {graphDepth = -1} projection
                `shouldSatisfy` \case
                    Left (InvalidGraphQuery _) -> True
                    _ -> False
            explore (defaultGraphQuery (EntityNode (RefJournal bought))) {graphLimitPerNode = 0} projection
                `shouldSatisfy` \case
                    Left (InvalidGraphQuery _) -> True
                    _ -> False

        it "rejects a history with a duplicated Tx" $ do
            (history, _, _) <- scenario
            let
                txs = [(header, toList events) | (header, events) <- historyTxs history]
            projectTrace (txs <> take 1 txs)
                `shouldSatisfy` \case
                    Left (InvalidHistory _) -> True
                    _ -> False

        it "rejects a history whose parent Tx is missing" $ do
            (history, _, _) <- scenario
            let
                txs = [(header, toList events) | (header, events) <- historyTxs history]
            projectTrace (drop 1 txs)
                `shouldSatisfy` \case
                    Left (InvalidHistory _) -> True
                    _ -> False

        it "an empty history projects to an empty graph" $ do
            projection <- either (fail . show) pure (projectTrace [])
            projectionEdges projection `shouldBe` []
            Map.null (projectionNodes projection) `shouldBe` True

    describe "取消・訂正の理由が関係に残る（FR-TRC-005）" $ do
        it "AC-034 reversal and correction edges in the rich history carry their reasons" $ do
            history <- richHistory
            projection <- projectionOf history
            let
                reasons =
                    [ reason
                    | e <- projectionEdges projection
                    , edgeRelation e `elem` [Reverses, Corrects, Supersedes]
                    , Just reason <- [edgeReason e]
                    ]
            reasons `shouldSatisfy` (not . null)
            -- 取消された消込の Allocates は終了理由を持つ
            [e | e <- projectionEdges projection, edgeRelation e == Allocates, not (isActiveEdge e)]
                `shouldSatisfy` all (isJust . edgeEndedReason)


flatten :: TraceTree -> [TraceTree]
flatten tree@(TraceNode _ children) = tree : concatMap (flatten . snd) children
flatten tree = [tree]


childrenOf :: TraceTree -> [(Edge, TraceTree)]
childrenOf (TraceNode _ children) = children
childrenOf _ = []
