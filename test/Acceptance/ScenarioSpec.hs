{- | 受入条件（要件定義書 25 章）のうち、複数のコンテキストをまたいで確かめるもの。

証憑と経済的事実・財務情報の双方向の追跡、未決済の債権債務があっても締められること、固定資産の帳簿価額を
取得から償却まで辿れること、未対応の資産評価を制約として示すこと、通信のプロセスなしで実際の帳簿に記帳できること。
-}
module Acceptance.ScenarioSpec (spec) where

import Data.Time (fromGregorian)
import System.Directory (createDirectory)
import System.FilePath ((</>))
import Test.Hspec

import Data.Set qualified as Set
import Data.Text qualified as T

import Application.Command.Asset.RunDepreciation (runDepreciation)
import Application.Command.Book.CreateBook (createBook)
import Application.Command.Closing.ClosePeriod (closePeriod)
import Application.Command.Env (Committed (..))
import Application.Command.Error (AppError (..))
import Application.Command.Evidence.LinkEvidence (linkEvidence)
import Application.Command.Evidence.RegisterEvidence (registerEvidence)
import Application.Command.Transaction.RecordTransaction (recordTransaction)
import Application.Port.Asset.RunDepreciation
import Application.Port.Closing.ClosePeriod (ClosePeriodRequest (..))
import Application.Port.Evidence.LinkEvidence (LinkEvidenceRequest (..))
import Application.Port.Evidence.RegisterEvidence (RegisterEvidenceResponse (..))
import Application.Port.Resolve.Reference (resolveEntry)
import Application.Port.Transaction.RecordTransaction
    ( RecordTransactionRequest (..)
    , RecordTransactionResponse (..)
    )
import Domain.Book
    ( BookError (..)
    , BookState
    , bookAssets
    , bookLedger
    , bookReports
    , emptyCheckInputs
    )
import Domain.Book.Account (Side (..))
import Domain.Book.Reporting (bookReportContext)
import Domain.Closing (ClosingError (..))
import Domain.Shared.Actor (declaredUser)
import Domain.Shared.Check (CheckResult (..), CheckStatus (..))
import Domain.Shared.Money (minor, toMoney)
import Domain.Shared.Ref (EntityRef (..))
import Infrastructure.OpenBook
import Query.Traceability
import Support.AppFixtures
import Support.Store (testKeys, testPeer)
import Support.TempDir (withTempDir)

import Domain.Asset qualified as Asset
import Domain.Book qualified
import Domain.Ledger.Journal qualified as Journal
import Domain.Reporting qualified as Report


-- | 根から辿れるノード（既出への参照を含む）。
reached :: Direction -> NodeRef -> TraceProjection -> IO (Set.Set NodeRef)
reached direction root projection =
    either (fail . show) (pure . nodes) $
        explore
            (defaultGraphQuery root) {graphDirection = direction, graphDepth = 12, graphLimitPerNode = 500}
            projection
    where
        nodes = \case
            TraceNode summary children -> Set.insert (summaryRef summary) (foldMap (nodes . snd) children)
            SeenAbove ref -> Set.singleton ref
            Truncated _ -> Set.empty


month :: Int -> T.Text
month m = "2027-" <> (if m < 10 then "0" else "") <> T.show m


-- | 締めに承認が必要な検証（承認なしで試したときに名指しされるもの）。
needingAcknowledgement :: Either AppError a -> [T.Text]
needingAcknowledgement = \case
    Left (Rejected [BookClosingError (Unacknowledged checks)]) -> map checkId checks
    _ -> []


openItemCheck :: BookState -> [CheckResult]
openItemCheck state = [r | r <- Domain.Book.checkBook emptyCheckInputs state, checkId r == "CHK-OPN-01"]


spec :: Spec
spec = describe "受入条件（25 章）" $ do
    describe "AC-024 AC-025 FR-TRC-024 証憑と会計情報の双方向の追跡" $ do
        it
            "AC-024 AC-025 each evidenced record reaches its evidence upstream, and the evidence reaches the accounting downstream"
            $ do
                sc <- scenario
                stored <- expectCommitted (registerEvidence (envOn 4) (scState sc) (evidenceRequest 'a'))
                linked <-
                    expectCommitted
                        ( linkEvidence
                            (envOn 5)
                            (committedState stored)
                            (LinkEvidenceRequest (scPurchaseFact sc) (responseEvidence (committedResponse stored)) Nothing)
                        )
                let
                    projection = projectTraceState (committedState linked)
                    links =
                        [ (edgeFrom e, edgeTo e)
                        | e <- projectionEdges projection
                        , edgeRelation e == EvidencedBy
                        , isActiveEdge e
                        ]
                links `shouldSatisfy` (not . null)
                evidenceReaches <-
                    traverse
                        ( \(subject, evidence) -> do
                            up <- reached Upstream subject projection
                            down <- reached Downstream evidence projection
                            pure
                                ( evidence `Set.member` up
                                , subject `Set.member` down
                                , any ((== JournalNode) . nodeKindOf) (Set.toList down)
                                )
                        )
                        links
                evidenceReaches `shouldSatisfy` all (\(up, down, _) -> up && down)
                -- 少なくとも一つの証憑から仕訳（財務情報の構成要素）に届く
                evidenceReaches `shouldSatisfy` any (\(_, _, journal) -> journal)

    describe "AC-045 FR-CLS-004 正常な未決済債権債務は締めを妨げない" $ do
        it "AC-045 closes a month with an open payable, without asking to acknowledge it" $ do
            created <- bookCreated
            bought <- committedState <$> expectCommitted (recordTransaction (envOn 2) created purchase)
            -- 未払金は未決済のまま（CHK-OPN-01 は情報として該当事項を示す）
            map (\r -> (checkStatus r, not (null (checkFindings r)))) (openItemCheck bought)
                `shouldBe` [(Info, True)]
            let
                attempt seed m state acks = closePeriod (envOn seed) state (ClosePeriodRequest (month m) acks emptyCheckInputs)
            january <- committedState <$> closedWithAcks (attempt 10 1 bought)
            needingAcknowledgement (attempt 11 2 january []) `shouldNotContain` ["CHK-OPN-01"]
            february <- committedState <$> closedWithAcks (attempt 12 2 january)
            map checkStatus (openItemCheck february) `shouldBe` [Info]

    describe "AC-047 FR-CLS-013 締め時点の財務情報の再現" $ do
        it "AC-047 reproduces every report of a close from the book as it was closed, after later records" $ do
            created <- bookCreated
            bought <-
                committedState
                    <$> expectCommitted (recordTransaction (envOn 2) created purchase {rtDate = fromGregorian 2027 1 15})
            january <-
                committedState
                    <$> closedWithAcks
                        (\acks -> closePeriod (envOn 10) bought (ClosePeriodRequest (month 1) acks emptyCheckInputs))
            later <- committedState <$> expectCommitted (recordTransaction (envOn 20) january purchase)
            -- 報告の基準は、締めが報告を確定した時点の帳簿（締めの Tx の直前）
            closeContext <- either (fail . show) pure (bookReportContext [] bought)
            laterContext <- either (fail . show) pure (bookReportContext [] later)
            let
                finalized = Report.allReports (bookReports january)
            map Report.finalizedKind finalized
                `shouldMatchList` [Report.TrialBalance, Report.BalanceSheet, Report.IncomeStatement]
            map (Report.verifyReport closeContext) finalized
                `shouldBe` map (const (Right Report.Reproduced)) finalized
            -- 後の帳簿で黙って計算し直さず、基準の違いとして示す
            map (Report.verifyReport laterContext) finalized
                `shouldBe` map (const (Left Report.ReportBasisMismatch)) finalized
            -- 後の記帳は締めた報告を書き換えない
            Report.allReports (bookReports later) `shouldBe` finalized

    describe "AC-063 FR-AST-010 帳簿価額を取得から償却まで辿る" $ do
        it
            "AC-063 the carrying amount falls by the posted depreciation, and the resource reaches its acquisition and depreciation journals"
            $ do
                a <- valued
                let
                    state = asState a
                    carrying s =
                        (\v -> Asset.carryingAmount v (bookLedger s) (read "2027-03-31"))
                            <$> Asset.findValuation (asResource a) (bookAssets s)
                c <-
                    expectCommitted
                        (runDepreciation (envOn 6) state (RunDepreciationRequest "2027-03" (read "2027-03-31") True))
                let
                    later = committedState c
                entries <-
                    traverse
                        (expectResolved . resolveEntry (bookLedger later) . depreciationEntry)
                        (responseDepreciations (committedResponse c))
                charged <-
                    case traverse (`Journal.findEntry` bookLedger later) entries of
                        Just found ->
                            pure
                                ( sum
                                    [ minor (toMoney amount)
                                    | e <- found
                                    , line <- Journal.journalLines e
                                    , Journal.lineSide line == Debit
                                    , let
                                        amount = Journal.lineAmount line
                                    ]
                                )
                        Nothing -> fail "a depreciation entry was not found"
                opening <- expectJust' "the carrying amount before" (carrying state)
                closing <- expectJust' "the carrying amount after" (carrying later)
                charged `shouldSatisfy` (> 0)
                minor closing `shouldBe` minor opening - charged
                let
                    projection = projectTraceState later
                down <- reached Both (EntityNode (RefResource (asResource a))) projection
                [e | e <- entries, EntityNode (RefJournal e) `Set.notMember` down] `shouldBe` []
                [n | n <- Set.toList down, nodeKindOf n == JournalNode]
                    `shouldSatisfy` ((> length entries) . length)

    describe "AC-065 FR-AST-015 未対応の資産評価を制約として示す" $ do
        it
            "AC-065 a report of the asset book states impairment and other unsupported valuations as limitations"
            $ do
                a <- valued
                reportContext <- either (fail . show) pure (bookReportContext [] (asState a))
                statement <-
                    either (fail . show) pure $
                        Report.report
                            reportContext
                            ( Report.ReportSpec
                                Report.BalanceSheet
                                (Report.AsOfDay (read "2027-12-31"))
                                Report.PostedOnly
                                (Report.snapshotTransaction reportContext)
                                1
                            )
                Report.statementLimitations statement `shouldSatisfy` any (T.isInfixOf "減損")

    describe "AC-090 NFR-LOC-001 通信なしの記帳" $ do
        it "AC-090 records and keeps a transaction in a real book with no sync process or network" $
            withTempDir \dir -> do
                let
                    root = dir </> "book"
                createDirectory root
                blank <- openBook testKeys testPeer (declaredUser "owner") root >>= either (fail . show) pure
                code <- newRecoveryCode
                initial <- prepareBook blank code >>= either (fail . show) pure
                (created, _) <-
                    runUseCase initial (\env st -> createBook env st createRequest) >>= either (fail . show) pure
                (_, response) <-
                    runUseCase created (\env st -> recordTransaction env st purchase) >>= either (fail . show) pure
                reopened <- openBook testKeys testPeer (declaredUser "owner") root >>= either (fail . show) pure
                resolveEntry (bookLedger (openedState reopened)) (responseEntry response)
                    `shouldSatisfy` either (const False) (const True)
    where
        expectJust' what = maybe (fail ("expected " <> what)) pure
