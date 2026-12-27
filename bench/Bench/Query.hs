{-# LANGUAGE RecordWildCards #-}

-- | 照会と説明のベンチ。
module Bench.Query (queryBenchmarks) where

import Data.Time.Calendar (fromGregorian)
import Data.Time.Clock (UTCTime (..))
import Test.Tasty.Bench

import Data.Text qualified as T

import Bench.Material
import Domain.Book (TxHeader (..), bookChart)
import Domain.Book.Transaction (TxLink (..), linearize)
import Domain.Event (DomainEvent (..))
import Domain.Ledger.JournalEntry (LedgerState, entryId, findPostedEntries, lineIds)
import Domain.Master.Counterparty (emptyCounterparties)
import Domain.Shared.Actor (declaredUser)
import Domain.Shared.Id (Id (..))
import Domain.Shared.Occasion (Occasion (..))
import Domain.Shared.Ref (EntityRef (RefFact, RefJournal))
import Query.Explanation (explainBalance)
import Query.FinancialView (journalBook, openItemRows, trialBalance)
import Query.History (knowledgeAt)
import Query.JournalView (journalView)
import Query.OpenItemView (emptyOpenItemProjection)
import Query.RecordSearch (RecordFilter (..), anyRecord, findRecords)
import Query.StatementTable (statementTable)
import Query.StatusView (statusView)
import Query.SubaccountBalanceView (subaccountBalanceView)
import Query.Traceability
    ( NodeRef (EntityNode)
    , defaultGraphQuery
    , explore
    , exploreHistory
    , projectTrace
    , projectionEdges
    , projectionNodes
    )
import Support.History

import Domain.Evidence qualified as Evidence
import Domain.Reporting qualified as Report
import Query.ExploratorySearch qualified as Explore
import Query.OpenItemView qualified as OpenItems


queryBenchmarks :: Material -> [Benchmark]
queryBenchmarks Material {..} =
    [ bgroup
        "query"
        [ bench "journal view (300 transactions)" (whnf (length . show . journalView) (ledgerOf many))
        , bench
            "financial journal book (300 transactions)"
            (whnf (length . show . journalBook . historyState) many)
        , bench
            "trial balance (300 transactions)"
            (whnf (length . show . trialBalance (fromGregorian 2027 12 31) . historyState) many)
        , bench
            "exploratory projection (300 transactions)"
            (whnf (sum . map (T.length . Explore.documentText) . Explore.projectDocuments) (historyState many))
        , bench
            "exploratory matching (300 documents, 100 candidates)"
            ( whnf
                ( \docs ->
                    length
                        ( Explore.exploreHits
                            (Explore.matchCandidates docs [(Explore.documentId d, 1) | d <- take 100 (reverse docs)])
                        )
                )
                (Explore.projectDocuments (historyState many))
            )
        , bench
            "open item rows (300 transactions)"
            (whnf (length . show . openItemRows (fromGregorian 2027 12 31) . historyState) many)
        , bench
            "statement table (300 transactions)"
            ( whnf
                ( either (const 0) (length . show . fst)
                    . statementTable Report.TrialBalance (Report.AsOfDay (fromGregorian 2027 12 31)) Report.PostedOnly
                    . historyState
                )
                many
            )
        , bench
            "record search (300 transactions)"
            ( whnf
                ( either
                    (const 0)
                    (length . findRecords anyRecord {filterText = Just (T.pack "100"), filterAmount = Just 1000})
                    . projectTrace
                )
                (txsOf many)
            )
        , bench
            "status (300 transactions)"
            ( whnf
                ( length
                    . show
                    . statusView Nothing (fromGregorian 2027 12 31) (UTCTime (fromGregorian 2027 12 31) 0)
                    . historyState
                )
                many
            )
        , bench "open items (300 transactions)" (whnf (openItems (ledgerOf many)) (txsOf many))
        , bench
            "subaccount balances (300 transactions)"
            ( whnf
                ( length
                    . show
                    . ( \h ->
                            subaccountBalanceView
                                (bookChart (historyState h))
                                (ledgerOf h)
                                (accountIdOf "1012" h)
                                (fromGregorian 2027 12 31)
                      )
                )
                many
            )
        , bench
            "knowledge at (rich)"
            (whnf (length . show . knowledgeAt (fromGregorian 2027 12 31)) (historyState rich))
        , bench "lineage (closing)" (whnf (either (const ()) deepForce . linearize . map fst) (txsOf closing))
        , bench
            "trace projection (300 transactions)"
            (whnf (either (const 0) (length . projectionEdges) . projectTrace) (txsOf many))
        , -- 証憑のリンクが Tx ごとに増える（変わったものだけを作り直さないと、件数の二乗になる）
          bench
            "trace projection (2000 evidence links)"
            (whnf (either (const 0) (length . projectionEdges) . projectTrace) linkedEvidence)
        , -- ノードの要約まで評価する（再生の途中の状態を未評価のまま抱えると、ここで極端に遅くなる）
          bench
            "trace projection with node summaries (300 transactions)"
            (whnf (either (const 0) (length . show . projectionNodes) . projectTrace) (txsOf many))
        , bench
            "trace graph (rich)"
            ( whnf
                ( \h -> case projectTrace (txsOf h) of
                    Left _ -> 0
                    Right projection -> case journalRoot projection of
                        Nothing -> 0
                        Just root ->
                            either (const 0) (length . show) (explore (defaultGraphQuery root) projection)
                )
                rich
            )
        , -- 1 件の照会（全体の射影を作らない）
          bench
            "trace one record (300 transactions)"
            ( whnf
                ( \h -> case findPostedEntries (ledgerOf h) of
                    [] -> 0
                    entry : _ ->
                        either (const 0) (length . show) $
                            exploreHistory
                                (historyState h)
                                (txsOf h)
                                (defaultGraphQuery (EntityNode (RefJournal (entryId entry))))
                )
                many
            )
        , bench
            "explain balance (300 transactions)"
            ( whnf
                ( \h -> case projectTrace (txsOf h) of
                    Left _ -> 0
                    Right projection ->
                        either
                            (const 0)
                            (length . show)
                            (explainBalance projection (accountIdOf "1012" h) Nothing)
                )
                many
            )
        ]
    ]


-- | 証憑を取得して対象に結び付ける Tx の並び（@n@ 件）。
linkedEvidence :: [(TxHeader, [DomainEvent])]
linkedEvidence =
    [ (header i, [EvidenceEvent (Evidence.EvidenceAcquired e)] <> map EvidenceEvent (linkEvents i e))
    | (i, e) <- zip [1 ..] (Evidence.findAllEvidence state)
    ]
    where
        state = acquired 2000
        header i =
            TxHeader
                (Id (uuidOf 0))
                (Id (uuidOf i))
                (if i == 1 then Genesis else Follows (Id (uuidOf (i - 1))))
                (declaredUser "owner")
                (UTCTime (fromGregorian 2027 1 1) 0)
        linkEvents i e =
            either (const []) id $
                Evidence.decide
                    (Evidence.EvidenceContext (const True) (\_ _ -> Nothing) emptyCounterparties Recording)
                    ( Evidence.LinkEvidence
                        (Id (uuidOf (i + 10000)))
                        (RefFact (Id (uuidOf (i + 20000))))
                        (Evidence.evidenceId e)
                    )
                    state


-- | 投影を組み立て、記帳したすべての明細の未消込を問い合わせる。
openItems :: LedgerState -> [(TxHeader, [DomainEvent])] -> Int
openItems ledger txs =
    length
        ( show
            [ OpenItems.findOpenItemView (fromGregorian 2027 12 31) l projection
            | e <- findPostedEntries ledger
            , l <- lineIds e
            ]
        )
    where
        projection = foldl' OpenItems.applyEvent emptyOpenItemProjection (concatMap snd txs)
