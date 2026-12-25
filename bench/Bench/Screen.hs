{-# LANGUAGE RecordWildCards #-}

-- | 画面の組み立てのベンチ。
module Bench.Screen (screenBenchmarks) where

import Brick.Main (renderWidget)
import Data.Foldable (toList)
import Data.Time.Calendar (fromGregorian)
import Data.Time.LocalTime (utc)
import Data.UUID.Types (fromWords)
import Graphics.Vty.PictureToSpans (displayOpsForPic)
import Test.Tasty.Bench

import Data.Map.Strict qualified as Map
import Data.Text qualified as T

import Bench.Material
import Domain.Book
    ( TxHeader (..)
    , bookTransactionIds
    , emptyBookState
    )
import Domain.LegalRule
import Domain.Shared.Id (Id (..), Kind (..))
import Domain.Shared.IdResolution (displayIdAmong)
import Interface.Catalog.Language (Language (..))
import Interface.Controller.Management.Budget
    ( ManagementTab (..)
    , defaultSelection
    )
import Interface.Presenter.Actor.Subject (subjectText)
import Interface.Presenter.History.Log (logFormat, presentLog)
import Interface.Presenter.Journal.JournalList (presentJournal)
import Interface.Presenter.LegalRule.Review (presentRuleBasis)
import Interface.Presenter.Management.Budget (presentManagement)
import Interface.Presenter.Master.Lookup (presentLookup)
import Interface.Presenter.Master.MasterList (presentMaster)
import Interface.View.Retro (intervalCells, sparklineText, stackedWidths, tableWidget)
import Query.ActorView (subjectView)
import Query.Log (mentionedIds, transactionLog)
import Query.ManagementView (recordedOn)
import Support.History


screenBenchmarks :: Material -> [Benchmark]
screenBenchmarks Material {..} =
    [ bgroup
        "presenter"
        [ bench
            "table on a 120x40 screen (10000 rows)"
            ( whnf
                ( \chosen ->
                    sum . map length . toList . fmap toList $
                        displayOpsForPic
                            (renderWidget Nothing [tableWidget () [3] ["ID", "日付", "摘要", "金額"] tableRows chosen] (120, 40))
                            (120, 40)
                )
                5000
            )
        , bench
            "log lines (300 transactions)"
            ( whnf
                ( \txs ->
                    either
                        (const 0)
                        ( sum
                            . map T.length
                            . presentLog
                                English
                                ( logFormat
                                    utc
                                    (map (txId . fst) txs)
                                    (mentionedIds txs)
                                    (subjectText English . subjectView emptyBookState)
                                )
                        )
                        (transactionLog Map.empty Nothing txs)
                )
                (txsOf many)
            )
        , bench
            "short ids (100 shown among 10000)"
            ( whnf
                (\ids -> sum (map (T.length . displayIdAmong ids) (take 100 ids)))
                [ Id (fromWords 0x0194d0aa 0x5b1e7c3d 0x9e2f1a2b (fromIntegral n)) :: Id 'KEvidence
                | n <- [1 :: Int .. 10000]
                ]
            )
        , bench
            "rule basis (1000 rules, both languages)"
            ( whnf
                ( \set ->
                    length
                        (show [presentRuleBasis lang r | lang <- [English, Japanese], r <- ruleSetRules set])
                )
                (rules 500)
            )
        , bench
            "journal screen (300 transactions)"
            (whnf (length . show . presentJournal Japanese (Just "bench") mempty . historyState) many)
        , bench
            "lookup suggestions (every master, rich history)"
            ( whnf
                ( \s ->
                    length
                        (show [presentLookup Japanese l typed s | l <- [minBound .. maxBound], typed <- ["", "1", "5"]])
                )
                (historyState rich)
            )
        , bench
            "management charts (1000 segments, 10000 points)"
            ( whnf
                ( \shares ->
                    sum (stackedWidths 80 shares)
                        + T.length (sparklineText [sin (fromIntegral i) | i <- [1 .. 10000 :: Int]])
                        + T.length (intervalCells 80 (-1000000) 1000000 (-500000, 0, 500000) (Just 1))
                )
                [fromIntegral i | i <- [1 .. 1000 :: Int]]
            )
        , bench
            "book as recorded by a day (300 transactions)"
            ( whnf
                (\txs -> length . bookTransactionIds <$> recordedOn utc txs (fromGregorian 2027 12 31))
                (txsOf many)
            )
        , bench
            "management screen (every tab, rich history)"
            ( whnf
                ( \s ->
                    length
                        ( show
                            [ presentManagement
                                Japanese
                                (fromGregorian 2027 12 31)
                                tab
                                defaultSelection
                                (recordedOn utc (txsOf rich))
                                s
                            | tab <- [BudgetTab', AllocationTab', ForecastTab']
                            ]
                        )
                )
                (historyState rich)
            )
        , bench
            "master screen (every tab, rich history)"
            ( whnf
                ( \s ->
                    length
                        (show [presentMaster Japanese (fromGregorian 2026 12 20) tab s | tab <- [minBound .. maxBound]])
                )
                (historyState rich)
            )
        ]
    ]


tableRows :: [[T.Text]]
tableRows =
    [ ["JE-" <> T.show (i * 7919), "2026-04-01", "摘要" <> T.show i, "1,234,567"]
    | i <- [1 .. 10000 :: Int]
    ]
