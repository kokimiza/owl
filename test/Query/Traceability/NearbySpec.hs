-- | 1 件の照会で届く記録の分だけを作る探索（設計書 6.13.6）が、全体の射影からの探索と等しいこと。
module Query.Traceability.NearbySpec (spec) where

import Data.Foldable (for_, toList)
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Time.Calendar (Day, addDays, fromGregorian)
import Data.Traversable (for)
import Data.UUID.Types (fromWords)
import Test.Hspec
import Test.QuickCheck

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Application.Command.Book.CreateBook (createBook)
import Application.Command.Evidence.LinkEvidence (linkEvidence)
import Application.Command.Evidence.RegisterEvidence (registerEvidence)
import Application.Command.Evidence.UnlinkEvidence (unlinkEvidence)
import Application.Command.Transaction.RecordTransaction (recordTransaction)
import Application.Port.Evidence.LinkEvidence (LinkEvidenceRequest (..), LinkEvidenceResponse (..))
import Application.Port.Evidence.RegisterEvidence (RegisterEvidenceResponse (..))
import Application.Port.Evidence.UnlinkEvidence (UnlinkEvidenceRequest (..))
import Application.Port.Resolve.Reference.Node (resolveNodeRef)
import Application.Port.Transaction.RecordTransaction (RecordTransactionResponse (..))
import Domain.Book (BookState, TxHeader (..), TxLink (..), bookLedger)
import Domain.Event (DomainEvent (..))
import Domain.Ledger.Journal (entryId, findPostedEntries)
import Domain.Shared.DateRange (mkDateRange)
import Domain.Shared.Id (Id (..))
import Domain.Shared.Ref (EntityRef (..))
import Query.Traceability
import Query.Traceability.Fixture
import Support.AppFixtures (createRequest, evidenceRequest, purchase)
import Support.Fixtures (expectJust, expectRight)
import Support.History (History (..), Recorded, closingHistory, commit, recording, richHistory)

import Domain.Ledger.Journal qualified as Journal


type Txs = [(TxHeader, [DomainEvent])]


txsOf :: History -> Txs
txsOf history = [(header, toList events) | (header, events) <- historyTxs history]


-- | 全体の射影と、その状態。
wholeOf :: Txs -> Either TraceError (TraceProjection, BookState)
wholeOf txs = (\p -> (p, projectionState p)) <$> projectTrace txs


-- | どの記録も持たない ID。
nowhere :: NodeRef
nowhere = EntityNode (RefFact (Id (fromWords 8 8 8 8)))


-- | 起点になりうるもの：示されるすべてのノードと、どこにもないもの。
rootsOf :: TraceProjection -> [NodeRef]
rootsOf projection = nowhere : Map.keys (projectionNodes projection)


-- | 現在の状態から消え、履歴にだけ残る関係。
lostEdges :: BookState -> TraceProjection -> [Edge]
lostEdges state projection =
    [e | e <- projectionEdges projection, edgeIdentity e `Set.notMember` current]
    where
        current =
            Set.fromList
                (map edgeIdentity (concatMap snd (edgeGroupsOf (projectionBreakdowns projection) state)))
        edgeIdentity e = (edgeRelation e, edgeFrom e, edgeTo e, edgeAmount e, edgeEffectiveOn e)


{- | 'shuffledHistory' に加える変更：何も落とさない履歴を混ぜ、仕訳の一部を後の Tx で破棄する（下書きの破棄は、仕訳の
関係をすべて消す）。射影は検証しないので、転記した仕訳にも当てて、関係が消える場合を増やす。
-}
variedHistory :: [Recorded] -> Gen Txs
variedHistory recorded = do
    txs <- oneof [shuffledHistory recorded, pure [(h, toList es) | (h, es) <- recorded]]
    gone <-
        sublistOf
            [Journal.entryId e | (_, events) <- txs, JournalEvent (Journal.JournalDrafted e) <- events]
    slots <- vectorOf (length gone) (choose (length txs `div` 2, length txs - 1))
    pure
        [ (h, es <> [JournalEvent (Journal.JournalDraftDiscarded i) | (slot, i) <- zip slots gone, slot == n])
        | (n, (h, es)) <- zip [0 ..] txs
        ]


someQuery :: TraceProjection -> [TxRef] -> Gen GraphQuery
someQuery projection txs = do
    -- 関係のある記録と、消えた関係のある記録を多めに選ぶ
    root <-
        oneof $
            elements (rootsOf projection)
                : [ elements ends
                  | let
                        ends = concat [[edgeFrom e, edgeTo e] | e <- projectionEdges projection]
                  , not (null ends)
                  ]
                    <> [ elements ends
                       | let
                            ends = concat [[edgeFrom e, edgeTo e] | e <- projectionEdges projection, not (edgeActive e)]
                       , not (null ends)
                       ]
    direction <- elements [minBound .. maxBound]
    depth <- frequency [(1, choose (0, 2)), (3, choose (3, 10))]
    limit <- frequency [(3, choose (1, 3)), (1, pure 50)]
    relations <-
        frequency [(3, pure Nothing), (1, Just . Set.fromList <$> sublistOf [minBound .. maxBound])]
    kinds <-
        frequency [(3, pure Nothing), (1, Just . Set.fromList <$> sublistOf [minBound .. maxBound])]
    range <- frequency [(4, pure Nothing), (1, mkDateRange <$> someDay <*> someDay)]
    asOf <-
        frequency
            [ (4, pure Current)
            , (2, AccountingDay <$> someDay)
            , (1, RecordedTx . txRefId <$> elements txs)
            , (1, RecordedTime . txRefRecordedAt <$> elements txs)
            ]
    pure
        GraphQuery {
            graphRoot = root
            , graphDirection = direction
            , graphDepth = depth
            , graphRelations = relations
            , graphEntityKinds = kinds
            , graphDateRange = range
            , graphLimitPerNode = limit
            , graphAsOf = asOf
            }


someDay :: Gen Day
someDay = (`addDays` fromGregorian 2027 1 1) <$> choose (-30, 400)


spec :: Spec
spec = describe "6.13.6 FR-TRC-011 1 件の照会" $ do
    recorded <-
        runIO
            (traverse (fmap historyTxs) [fmap fst3 scenario, richHistory, closingHistory, reportedHistory])

    it "answers from every record of a book as exploring the whole projection does" $ do
        histories <-
            traverse (fmap txsOf) [fmap fst3 scenario, richHistory, closingHistory, reportedHistory]
        for_ histories \txs -> do
            (projection, state) <- expectRight "the projection" (wholeOf txs)
            length (rootsOf projection) `shouldSatisfy` (> 10)
            for_ (rootsOf projection) \root ->
                for_ [50, 2] \limit -> do
                    let
                        query = (defaultGraphQuery root) {graphLimitPerNode = limit}
                    exploreHistory state txs query `shouldBe` explore query projection

    it "answers the same for any history, direction, depth, limit, filter and point in time" $
        checkCoverage $
            withNumTests 400 $
                forAll (elements (map withFollowUps recorded) >>= variedHistory) \txs ->
                    case wholeOf txs of
                        Left e -> counterexample (show e) False
                        Right (projection, state) ->
                            forAll (someQuery projection [refOf h | (h, _) <- txs]) \query ->
                                let
                                    whole = explore query projection
                                    shown = either (const []) treeNodes whole
                                    lost = lostEdges state projection
                                    omitted = either (const []) truncated whole
                                in
                                    cover 6 (not (null omitted)) "some neighbours are left out"
                                        $ cover 12 (length shown > 3) "several records are reached"
                                        $ cover
                                            3
                                            (or [edgeFrom e `elem` shown && edgeTo e `elem` shown | e <- lost])
                                            "a relation that left the state is reached"
                                        $ exploreHistory state txs query === whole

    it "FR-TRC-011 reaches records through a relation that is only in the history" $ do
        (history, bought, _) <- scenario
        let
            txs = txsOf history
            root = EntityNode (RefJournal bought)
            -- 購入の仕訳を、最後の Tx で破棄する
            discarded = case reverse txs of
                (h, es) : earlier -> reverse ((h, es <> [JournalEvent (Journal.JournalDraftDiscarded bought)]) : earlier)
                [] -> []
        (projection, state) <- expectRight "the projection" (wholeOf discarded)
        tree <- expectRight "the trace" (exploreHistory state discarded (defaultGraphQuery root))
        Right tree `shouldBe` explore (defaultGraphQuery root) projection
        map nodeKindOf (treeNodes tree) `shouldContain` [DecisionNode]
        -- 判断からも、消えた仕訳へ届く
        decision <- case filter ((== DecisionNode) . nodeKindOf) (treeNodes tree) of
            d : _ -> pure d
            [] -> fail "no decision"
        back <- expectRight "the trace back" (exploreHistory state discarded (defaultGraphQuery decision))
        treeNodes back `shouldContain` [root]

    it
        "FR-GRP-009 goes past a relation recorded twice to the next record, however few neighbours it shows"
        $
        -- 判断の両隣の証憑と事実が、互いに二重につながる。事実からは、来た関係を除いた次の証憑へ届く
        for_ [('a', 'b'), ('b', 'a')] \(doubled, next) -> do
            ids <- newIORef Nothing
            history <- recording \r -> do
                _ <- commit r "create book" \e s -> createBook e s createRequest
                bought <- commit r "purchase" \e s -> recordTransaction e s purchase
                registered <- for ['a', 'b'] \c ->
                    (,) c . responseEvidence <$> commit r "register" \e s -> registerEvidence e s (evidenceRequest c)
                let
                    link subject c = do
                        evidence <- expectJust "the evidence" (lookup c registered)
                        responseLink <$> commit r "link" \e s -> linkEvidence e s (LinkEvidenceRequest subject evidence Nothing)
                    fact = responseFact bought
                _ <- link (responseDecision bought) doubled
                mistaken <- link fact doubled
                _ <- commit r "unlink" \e s -> unlinkEvidence e s (UnlinkEvidenceRequest mistaken "誤った関連付け")
                _ <- link fact doubled
                _ <- link fact next
                writeIORef ids (Just (responseDecision bought, lookup next registered))
            (decision, wanted) <- readIORef ids >>= expectJust "the records"
            root <- expectRight "the decision" (resolveNodeRef (historyState history) decision)
            further <-
                expectJust "the next evidence" wanted
                    >>= expectRight "the node" . resolveNodeRef (historyState history)
            projection <- projectionOf history
            [edgeActive e | e <- projectionEdges projection, edgeRelation e == EvidencedBy]
                `shouldMatchList` [True, True, True, False]
            let
                query =
                    (defaultGraphQuery root) {
                        graphLimitPerNode = 1
                        , graphRelations = Just (Set.fromList [EvidencedBy, Recognizes])
                        }
            tree <- expectRight "the trace" (exploreHistory (historyState history) (txsOf history) query)
            Right tree `shouldBe` explore query projection
            treeNodes tree `shouldContain` [further]

    it "9.11.7 follows merged branches, and leaves out the transactions a resolution excluded" $ do
        (history, _, _) <- scenario
        for_ [False, True] \excluding -> do
            branched <- expectBranches excluding (txsOf history)
            (projection, state) <- expectRight "the projection" (wholeOf branched)
            length (findPostedEntries (bookLedger state)) `shouldSatisfy` (> 0)
            Set.size (Set.fromList (map entryId (findPostedEntries (bookLedger state)))) `shouldBe` 2
            any ((== ClearingNode) . nodeKindOf) (Map.keys (projectionNodes projection))
                `shouldBe` not excluding
            for_ (rootsOf projection) \root ->
                exploreHistory state branched (defaultGraphQuery root)
                    `shouldBe` explore (defaultGraphQuery root) projection

    it "refuses an unknown record, a negative depth and a limit of zero, as before" $ do
        (history, bought, _) <- scenario
        let
            txs = txsOf history
            state = historyState history
            query = defaultGraphQuery (EntityNode (RefJournal bought))
        exploreHistory state txs (defaultGraphQuery nowhere) `shouldBe` Left (UnknownNode nowhere)
        exploreHistory state txs query {graphDepth = -1}
            `shouldBe` Left (InvalidGraphQuery "depth must not be negative")
        exploreHistory state txs query {graphLimitPerNode = 0}
            `shouldBe` Left (InvalidGraphQuery "limit must be positive")
    where
        refOf header = TxRef (txId header) (txRecordedAt header) (txActor header)
        -- 最後の Tx（消込）を、その前の Tx と並ぶ分岐にし、統合するか、解決で除外する
        expectBranches excluding txs = case reverse txs of
            (clearing, cleared) : (payment, paid) : (first', bought) : earlier -> do
                let
                    beside = clearing {txLink = Follows (txId first')}
                    parents = txId payment :| [txId clearing]
                    joined =
                        clearing {
                            txId = Id (fromWords 7 7 7 7)
                            , txLink =
                                if excluding
                                    then Resolves parents [] [txId clearing] "重複した消込"
                                    else Merges parents [txId clearing]
                            }
                pure (reverse earlier <> [(first', bought), (payment, paid), (beside, cleared), (joined, [])])
            _ -> fail "the scenario needs three transactions"
