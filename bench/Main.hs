{- | 実行時間とメモリの計測（tasty-bench。CLAUDE.md 8 の REFACTOR）。

テストで使う履歴（全種類のイベントを生む 'richHistory'、12 か月の締め）と、件数を増やした入力で、
ユースケース・再生・符号化・読み取りモデル・規則の選択・IPC の符号化を測る。
件数を増やす計測は、計算量の悪化（二乗になるなど）を見つけるためのもの。

使い方は justfile（@just bench@・@just bench-save@・@just bench-compare@）。
-}
module Main (main) where

import Brick.Main (renderWidget)
import Control.Exception (evaluate)
import Data.Aeson (Value, decode, eitherDecode)
import Data.Data (Data, gmapQ)
import Data.Foldable (toList, traverse_)
import Data.List (unsnoc)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Time.Calendar (Day, fromGregorian)
import Data.Time.Clock (UTCTime (..))
import Data.Time.LocalTime (utc)
import Data.UUID.Types (UUID, fromWords)
import Graphics.Vty.PictureToSpans (displayOpsForPic)
import Test.Tasty.Bench

import Data.ByteArray qualified as BA
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BC
import Data.ByteString.Lazy qualified as LBS
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Data.UUID.Types qualified as UUID

import Application.Command.Book.CreateBook (createBook)
import Application.Command.Merge (conflictReport, mergeBranchesWithDigests, mergedTx)
import Application.Command.Transaction.RecordTransaction (recordTransaction)
import Domain.Actor.Assertion (PasskeyAssertion (..))
import Domain.Book
    ( BookState
    , TxHeader (..)
    , bookChart
    , bookCounterparties
    , bookHead
    , bookLedger
    , bookYears
    , checkBook
    , emptyBookState
    , emptyCheckInputs
    )
import Domain.Book.Account (AccountType (..), Side (..))
import Domain.Book.Transaction (TxLink (..), linearize)
import Domain.Decision (PeriodEffect (..))
import Domain.Event (DomainEvent (..))
import Domain.Evidence (hashContent)
import Domain.Ledger.JournalEntry (LedgerState, findPostedEntries, lineIds)
import Domain.LegalRule
import Domain.Master.Counterparty (emptyCounterparties)
import Domain.Preservation.Retention
    ( DocumentCategory (..)
    , RetentionInput (..)
    , RetentionResult (..)
    , calculateRetention
    )
import Domain.Shared.Actor (declaredUser)
import Domain.Shared.DateRange (DateRange)
import Domain.Shared.Digest (Digest, HashPurpose (..), sha256Text)
import Domain.Shared.Epoch (Epoch (..))
import Domain.Shared.Id (Id (..), Kind (..))
import Domain.Shared.IdResolution (displayIdAmong)
import Domain.Shared.Money (Currency (JPY), Money (..), Positive, RoundingMethod (Down), mkPositive)
import Domain.Shared.Reason (mkReason)
import Domain.Shared.Ref (EntityRef (RefFact))
import Domain.Taxpayer (Filing (..), PeriodProfile)
import Infrastructure.Codec (TxBody (..), canonicalJson, decodeTxBody, encodeTxBody)
import Infrastructure.Codec.Redactable (FilledBody (..), SaltSeed, fillBody, newSaltSeed, sealBody)
import Infrastructure.Crypto (open, seal)
import Infrastructure.ExportFile (renderExport)
import Infrastructure.Ipc.Message (ToEngine (..), encodeToEngine, parseAddress, renderAddress)
import Infrastructure.Storage.S3
    ( S3Config
    , S3Credentials (..)
    , S3Request (..)
    , S3Response (..)
    , mkS3Config
    , parseHttpResponse
    , signRequest
    )
import Infrastructure.Storage.Sealed (openOriginal, sealOriginal)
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
import Interface.View.Notice (wrapLine)
import Interface.View.Retro (intervalCells, sparklineText, stackedWidths, tableWidget)
import Query.ActorView (subjectView)
import Query.Explanation (explainBalance)
import Query.Export
    ( AdvisorDocument (AdvisorBlueReturn)
    , ExportFormat (..)
    , advisorExport
    , allExport
    , emptyExportScope
    , hledgerExport
    , inspectionExport
    , journalExport
    , traceExport
    )
import Query.FinancialView (journalBook, openItemRows, trialBalance)
import Query.History (RecordedAt (..), asRecordedAt, knowledgeAt)
import Query.JournalView (journalView)
import Query.Log (mentionedIds, transactionLog)
import Query.MasterView (suggestJournalTemplates)
import Query.OpenItemView (emptyOpenItemProjection)
import Query.RecordSearch (RecordFilter (..), anyRecord, findRecords)
import Query.StatementTable (statementTable)
import Query.StatusView (statusView)
import Query.SubaccountBalanceView (subaccountBalanceView)
import Query.Traceability
    ( NodeKind (..)
    , NodeRef
    , defaultGraphQuery
    , explore
    , projectTrace
    , projectionEdges
    , projectionNodes
    , summaryKind
    )
import Support.AppFixtures (createRequest, purchase)
import Support.History
import Support.Rules (bundledRules)
import Support.TaxpayerFixtures (calendarYear, individualProfile)

import Domain.Actor qualified as Actor
import Domain.Book.Account qualified as Account
import Domain.Book.State qualified as BookState
import Domain.Contract qualified as Contract
import Domain.Contract.Schedule qualified as Schedule
import Domain.Deadline qualified as Deadline
import Domain.Evidence qualified as Evidence
import Domain.Master.JournalTemplate qualified as JournalTemplate
import Domain.Master.Office qualified as Office
import Domain.Membership qualified as Membership
import Domain.Period.FiscalYear qualified as Year
import Domain.Reporting qualified as Report
import Domain.Storage.Discovery qualified as Discovery
import Query.AdvancedForecast qualified as Advanced
import Query.EvidenceSearch qualified as Search
import Query.ExploratorySearch qualified as Explore
import Query.Forecast qualified as Forecast
import Query.OpenItemView qualified as OpenItems
import Query.ScheduleView qualified as ScheduleView


-- | 結果を最後まで評価する。帳簿の型はどれも 'Data' を導出しているので、'NFData' を足さずに済む。
deepForce :: Data a => a -> ()
deepForce x = x `seq` foldr seq () (gmapQ deepForce x)


{- | 計測の前に履歴を最後まで評価する。しないと、最初にその履歴を使うベンチの最初の数回が
遅延評価の残り（状態の再生など）を払い、どのベンチが先に走るかで計測が大きくぶれる。
-}
forced :: History -> IO History
forced h = do
    _ <- evaluate (deepForce (historyState h))
    _ <- evaluate (deepForce [(header, toList events) | (header, events) <- historyTxs h])
    pure h


-- | 取引を @n@ 件記録した帳簿の履歴。
transactions :: Int -> IO History
transactions n = recording \r -> do
    _ <- commit r "create book" \e s -> createBook e s createRequest
    traverse_
        (\i -> commit r ("transaction " <> show i) \e s -> recordTransaction e s purchase)
        [1 .. n]


-- | 履歴の現在の Tx を基準にした報告の文脈。
reportContextOf :: History -> Report.ReportContext
reportContextOf h =
    Report.ReportContext
        (bookChart s)
        (bookLedger s)
        (bookYears s)
        (fromMaybe (Id (fromWords 0 0 0 0)) (bookHead s))
        []
    where
        s = historyState h


balanceSheetOf :: History -> Report.ReportSpec
balanceSheetOf h =
    Report.ReportSpec
        Report.BalanceSheet
        (Report.AsOfDay (fromGregorian 2027 12 31))
        Report.PostedOnly
        (Report.snapshotTransaction (reportContextOf h))
        1


reportId :: Report.ReportId
reportId = Id (fromWords 0 0 0 1)


-- | 貸借対照表を確定・承認・交付した状態。途中で拒否されたら空。
issuedOf :: History -> Report.ReportState
issuedOf h = either (const Report.emptyReports) id $ do
    finalization <- Report.finalize (reportContextOf h) reportId (balanceSheetOf h) Report.emptyReports
    finalized <- case finalization of
        Report.NewReport event -> Right (Report.applyEvent Report.emptyReports event)
        Report.ExistingReport _ -> Left Report.LineageMismatch
    approved <-
        Report.applyEvent finalized <$> Report.approveReport reportId (fromGregorian 2027 12 31) finalized
    Report.applyEvent approved
        <$> Report.issueReport
            reportId
            (Report.Issuance (fromGregorian 2028 1 5) Report.Delivery "owner" Nothing Nothing)
            approved


restatement, reclassification :: Report.ReportLineage
restatement = Report.Restates reportId (Id (fromWords 0 0 0 2) :| [])
reclassification = either (error . show) (Report.Reclassifies reportId) (mkReason "bench")


-- | 交付済みの貸借対照表を修正する。修正再表示では、資産と負債の科目に 50 組の影響額を置く。
amend
    :: History
    -> Report.ReportLineage
    -> Report.ReportState
    -> Either Report.ReportError Report.Finalization
amend h lineage =
    Report.amendReport
        (Report.AmendContext chart (bookYears s) effects)
        (Id (fromWords 0 0 0 3))
        (Report.ReportEdition "amended" [] lineage)
    where
        s = historyState h
        chart = bookChart s
        effects =
            [ (Id (fromWords 0 0 0 2), PeriodEffect year account (Money JPY units) Nothing)
            | year <- take 1 (map Year.fiscalYearId (Year.fiscalYears (bookYears s)))
            , (account, units) <- take 100 (cycle (zip (accountsOf Asset <> accountsOf Liability) [1, -1]))
            ]
        accountsOf kind = take 1 [Account.accountId a | a <- Account.findAllAccounts chart, Account.accountType a == kind]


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
                    (Evidence.EvidenceContext (const True) (\_ _ -> Nothing) emptyCounterparties)
                    ( Evidence.LinkEvidence
                        (Id (uuidOf (i + 10000)))
                        (RefFact (Id (uuidOf (i + 20000))))
                        (Evidence.evidenceId e)
                    )
                    state


-- | 内容の違う証憑を @n@ 件取得した状態（重複の検査は件数に比例する）。
acquired :: Int -> Evidence.EvidenceState
acquired n = foldl' step Evidence.emptyEvidenceState [1 .. n]
    where
        step s i = either (const s) (foldl' Evidence.applyEvent s) (Evidence.decide ctx (command i) s)
        ctx = Evidence.EvidenceContext (const False) (\_ _ -> Nothing) emptyCounterparties
        command i =
            Evidence.AcquireEvidence
                (Id (uuidOf i))
                Evidence.EvidenceInput {
                    Evidence.eiArtifact = Id (uuidOf (i + n))
                    , Evidence.eiHash = hashContent (BC.pack (show i))
                    , Evidence.eiSize = 1024
                    , Evidence.eiMediaType = "application/pdf"
                    , Evidence.eiOriginalName = "invoice.pdf"
                    , Evidence.eiAcquisition =
                        Evidence.Acquisition
                            Evidence.WebDownload
                            (UTCTime (fromGregorian 2027 1 1) 0)
                            (declaredUser "owner")
                            Nothing
                            Nothing
                    , Evidence.eiKind = Evidence.Invoice
                    , Evidence.eiCounterparty = Nothing
                    , Evidence.eiNote = Nothing
                    }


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


-- | 50 件ずつの組を 20 回採用した状態（版は合わせて 2000）。
adoptedTwenty :: LegalRuleState
adoptedTwenty =
    foldl'
        applyEvent
        emptyLegalRuleState
        [ RuleSetAdopted (rulesIn (T.pack ("set-" <> show k)) [k * 50 + 1 .. k * 50 + 50])
        | k <- [0 .. 19 :: Int]
        ]


uuidOf :: Int -> UUID
uuidOf i = fromWords 0 0 0 (fromIntegral i)


-- | 規則 @n@ 件それぞれに 2 つの版がある組（架空のデータ）。
rules :: Int -> RuleSet
rules n = rulesIn "bench" [1 .. n]


-- | 番号 @is@ の規則それぞれに 2 つの版がある、版 @v@ の組。
rulesIn :: T.Text -> [Int] -> RuleSet
rulesIn setVersion is =
    either (error . show) id
        $ mkRuleSet (fromMaybe (error "set version") (mkRuleSetVersion setVersion))
        $ concat
            [ [ rule i 1 (fromGregorian 2026 10 1) (Just (fromGregorian 2027 9 30))
              , rule i 2 (fromGregorian 2027 10 1) Nothing
              ]
            | i <- is
            ]
    where
        rule i v from until' =
            LegalRule {
                ruleId = ruleIdOf i
                , ruleVersion = fromMaybe (error "version") (mkRuleVersion v)
                , ruleName = Nothing
                , appliesTo = anyone
                , effective = EffectivePeriod (fromGregorian 2026 4 1) from until'
                , preconditions = []
                , value = Percentage 0.2
                , exceptions = []
                , evaluator = EvaluatorVersion 1
                , source =
                    Source
                        "国税庁"
                        "bench"
                        "https://www.nta.go.jp/bench"
                        (fromGregorian 2025 4 1)
                        "1"
                        (Just (fromGregorian 2026 12 1))
                , review = PrimarySourceChecked
                }


ruleIdOf :: Int -> RuleId
ruleIdOf i = fromMaybe (error "rule id") (mkRuleId (T.pack ("bench.rule-" <> show i)))


-- | 科目コードの識別子（標準勘定科目にあるもの）。
accountIdOf :: T.Text -> History -> Account.AccountId
accountIdOf code h =
    maybe
        (error "account")
        Account.accountId
        (Account.findAccountByCode code (bookChart (historyState h)))


-- | 事業所を @n@ 件登録した状態（最初の事業所が主たる事業所）。
offices :: Int -> Office.OfficeState
offices n =
    foldl'
        Office.applyEvent
        Office.emptyOffices
        [ Office.OfficeRegistered (officeIdOf i) officeInput (i == 1)
        | i <- [1 .. n]
        ]


officeIdOf :: Int -> Office.OfficeId
officeIdOf i = Id (fromWords 0 0 1 (fromIntegral i))


amount :: Positive
amount = fromMaybe (error "amount") (either (const Nothing) Just (mkPositive (Money JPY 3000)))


-- | 仕訳辞書を @n@ 件登録した状態（消耗品費／普通預金、金額は記帳時）。
templates :: History -> Int -> JournalTemplate.JournalTemplateState
templates h n =
    foldl'
        JournalTemplate.applyEvent
        JournalTemplate.emptyJournalTemplates
        [ JournalTemplate.JournalTemplateRegistered
            (Id (fromWords 0 0 2 (fromIntegral i)))
            ( JournalTemplate.JournalTemplateInput
                (T.pack ("template-" <> show i))
                [T.pack ("term-" <> show i)]
                "消耗品の購入"
                ( JournalTemplate.TemplateLine (accountIdOf "5110" h) Nothing Nothing Debit Nothing
                    :| [JournalTemplate.TemplateLine (accountIdOf "1012" h) Nothing Nothing Credit Nothing]
                )
            )
        | i <- [1 .. n]
        ]


retentionOn :: DateRange -> DocumentCategory -> Day -> RetentionInput
retentionOn year category base =
    RetentionInput {
        retentionTaxpayer = IndividualBusiness
        , retentionFiling = BlueReturn
        , retentionCategory = category
        , retentionBaseDay = Just base
        , retentionBusinessYear = year
        , retentionConsumptionTaxPeriod = Nothing
        , retentionDeductionClaimed = Nothing
        , retentionLossYear = Nothing
        , retentionFilingExtension = 0
        }


officeInput :: Office.OfficeInput
officeInput = Office.OfficeInput "本店" (Office.OfficeAddress Nothing ("東京都" :| [])) (fromGregorian 2027 1 1)


-- | 抹消できる値を署名の対象から分け、照合して戻す（9.15.3）。戻した値の数。
restored :: SaltSeed -> [Value] -> Int
restored seed = sum . map (either (const 0) filledSlots . fillBody . sealBody seed)


-- | 親の TxDigest は親の ID から作る（Codec だけを測る）。
encodeTx :: TxHeader -> [DomainEvent] -> LBS.ByteString
encodeTx header events =
    either
        (const "")
        canonicalJson
        (encodeTxBody (\(Id u) -> Just (sha256Text (T.pack (show u)))) UUID.nil (Epoch 1) header events)


decodeTx :: LBS.ByteString -> Either String [DomainEvent]
decodeTx bytes = bodyEvents <$> (eitherDecode bytes >>= decodeTxBody)


-- | 末端から空の Tx で二つに分岐した履歴（統合・競合判定の計測用）。
diverged :: History -> [(TxHeader, [DomainEvent])]
diverged h = case unsnoc txs of
    Nothing -> txs
    Just (_, (tipHeader, _)) ->
        let
            branch n = tipHeader {txId = Id (fromWords 0 0 0 n), txLink = Follows (txId tipHeader)}
        in
            txs <> [(branch 9101, []), (branch 9102, [])]
    where
        txs = [(header, toList events) | (header, events) <- historyTxs h]


benchS3Config :: S3Config
benchS3Config = either (error . show) id (mkS3Config "http://127.0.0.1:9000" "us-east-1" "bucket" "owl/")


benchS3Credentials :: S3Credentials
benchS3Credentials = S3Credentials "AKIDEXAMPLE" (BA.convert (BS.replicate 32 9))


benchS3Request :: S3Request
benchS3Request =
    S3Request "PUT" "/bucket/owl/object" [] (BS.replicate 65536 42)


benchHttpResponse :: BC.ByteString
benchHttpResponse =
    "HTTP/1.1 200 OK\r\nContent-Length: 65536\r\n\r\n" <> BS.replicate 65536 42


main :: IO ()
main = do
    let
        cryptoKey = BA.convert (BS.replicate 32 7)
        plaintext = BS.replicate 4096 42
        aad = "owl/benchmark"
    (nonce, ciphertext) <- seal cryptoKey aad plaintext >>= either fail pure
    benchSealed <-
        sealOriginal
            (1, BA.convert (BS.replicate 32 7))
            (Id (fromWords 0 0 0 1))
            (Id (fromWords 0 0 0 2))
            (BS.replicate 65536 42)
            >>= maybe (fail "seal") pure
    rich <- forced =<< richHistory
    closing <- forced =<< closingHistory
    many <- forced =<< transactions 300
    bundled <- bundledRules
    seed <- newSaltSeed
    year <- calendarYear 2026
    let
        txsOf h = [(header, toList events) | (header, events) <- historyTxs h]
        journalRoot projection =
            case [ ref | (ref, summary) <- Map.toList (projectionNodes projection), summaryKind summary == JournalNode
                 ] of
                ref : _ -> Just (ref :: NodeRef)
                [] -> Nothing
        encoded h = map (uncurry encodeTx) (txsOf h)
        latest = AtTime (UTCTime (fromGregorian 2100 1 1) 0)
        ledgerOf = bookLedger . historyState
        evidenceSizes = [100, 400]
    let
        searchRows = mapMaybe (Search.projectEvidence emptyBookState) (Evidence.findAllEvidence (acquired 400))
    defaultMain
        [ bgroup
            "management"
            [ bench
                "cash flow forecast (1000 runs, 20 items)"
                ( whnf
                    ( length
                        . show
                        . Forecast.cashFlowForecast
                            Forecast.ForecastSpec {
                                Forecast.fsBaseTx = Nothing
                                , Forecast.fsOrigin = fromGregorian 2027 4 1
                                , Forecast.fsHorizon = 12
                                , Forecast.fsStep = Forecast.WeekStep
                                , Forecast.fsFloor = Money JPY 0
                                , Forecast.fsRuns = 1000
                                , Forecast.fsSeed = 42
                                , Forecast.fsModel = "settlement-dts/1"
                                , Forecast.fsLevels = [1 / 2, 4 / 5, 19 / 20]
                                }
                            (Money JPY 1000000)
                            Nothing
                            benchTraining
                            benchForecastItems
                    )
                    []
                )
            , bench
                "kaplan-meier (1000 observations)"
                (whnf (length . Forecast.kaplanMeier) benchTraining)
            , bench
                "bsts forecast (48 points, 500 draws)"
                ( whnf
                    ( length
                        . show
                        . Advanced.fitBsts (Advanced.BstsSpec 12 12 42 500)
                    )
                    [100 + fromIntegral (t `mod` 12) | t <- [0 .. 47 :: Int]]
                )
            , bench
                "hierarchical hazard (400 observations, 500 iterations)"
                ( whnf
                    (length . show . Advanced.fitHierarchicalHazard 42 500)
                    [ Advanced.GroupObservation
                        (T.pack ("group" <> show (i `mod` 8)))
                        1
                        (even i)
                        []
                    | i <- [1 .. 400 :: Int]
                    ]
                )
            , bench
                "absorbing markov (12 bands)"
                ( whnf
                    (length . show . uncurry Advanced.absorbingAnalysis)
                    ( [ [if i == j then 0.5 else if j == i + 1 then 0.3 else 0 | j <- [0 .. 11 :: Int]]
                      | i <- [0 .. 11 :: Int]
                      ]
                    , replicate 12 [0.15, 0.05]
                    )
                )
            ]
        , bgroup
            "crypto"
            [ bench "seal 4 KiB" (whnfIO (either (const 0) (BS.length . snd) <$> seal cryptoKey aad plaintext))
            , bench "open 4 KiB" (whnf (either (const 0) BS.length . open cryptoKey nonce aad) ciphertext)
            ]
        , bgroup
            "application"
            [ bench "rich history (every use case)" (whnfIO (deepForce . historyState <$> richHistory))
            , bench "closing history (12 months)" (whnfIO (deepForce . historyState <$> closingHistory))
            , bench "record 100 transactions" (whnfIO (deepForce . historyState <$> transactions 100))
            , bench "record 300 transactions" (whnfIO (deepForce . historyState <$> transactions 300))
            ]
        , bgroup
            "replay"
            [ bench "rich" (whnf (either (const ()) deepForce . asRecordedAt latest) (txsOf rich))
            , bench "300 transactions" (whnf (either (const ()) deepForce . asRecordedAt latest) (txsOf many))
            ]
        , bgroup
            "codec"
            [ bench "encode rich" (whnf (sum . map LBS.length . encoded) rich)
            , bench
                "decode rich"
                (whnf (length . mapMaybe (either (const Nothing) Just . decodeTx)) (encoded rich))
            , bench
                "separate and restore the redactable values (300 transactions)"
                (whnf (restored seed) (mapMaybe decode (encoded many)))
            , bench "encode 300 transactions" (whnf (sum . map LBS.length . encoded) many)
            , bench
                "decode 300 transactions"
                (whnf (length . mapMaybe (either (const Nothing) Just . decodeTx)) (encoded many))
            ]
        , bgroup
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
                (whnf (length . show . statusView Nothing (fromGregorian 2027 12 31) . historyState) many)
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
        , bgroup
            "sync"
            [ bench
                "merge diverged (closing)"
                ( whnf
                    ( either (const 0) (length . show . mergedTx)
                        . mergeBranchesWithDigests (Id (fromWords 0 0 0 9101)) mempty
                    )
                    (diverged closing)
                )
            , bench
                "conflict report (closing)"
                (whnf (either (const 0) (length . show) . conflictReport) (diverged closing))
            ]
        , bgroup
            "reporting"
            [ bench
                "balance sheet (300 transactions)"
                (whnf (either (const ()) deepForce . Report.report (reportContextOf many)) (balanceSheetOf many))
            , bench
                "restate with 100 effects (300 transactions)"
                (whnf (either (const ()) deepForce . amend many restatement) (issuedOf many))
            , bench
                "reclassify (300 transactions)"
                (whnf (either (const ()) deepForce . amend many reclassification) (issuedOf many))
            ]
        , bgroup
            "export"
            [ bench
                "journal csv (300 transactions)"
                ( whnf
                    ( either (const 0) (BS.length . renderExport [])
                        . journalExport ExportCsv emptyExportScope
                        . historyState
                    )
                    many
                )
            , bench
                "journal json (300 transactions)"
                ( whnf
                    ( either (const 0) (BS.length . renderExport [])
                        . journalExport ExportJson emptyExportScope
                        . historyState
                    )
                    many
                )
            , bench
                "trace json (rich)"
                ( whnf
                    ( \h -> case projectTrace (txsOf h) of
                        Left _ -> 0
                        Right projection ->
                            BS.length (renderExport [] (traceExport emptyExportScope Nothing projection))
                    )
                    rich
                )
            , bench
                "inspection json (rich)"
                ( whnf
                    ( \h -> case projectTrace (txsOf h) of
                        Left _ -> 0
                        Right projection ->
                            either
                                (const 0)
                                (BS.length . renderExport [])
                                (inspectionExport ExportJson emptyExportScope (historyState h) projection)
                    )
                    rich
                )
            , bench
                "hledger (300 transactions)"
                ( whnf
                    ( either (const 0) (BS.length . renderExport [])
                        . hledgerExport emptyExportScope
                        . historyState
                    )
                    many
                )
            , bench
                "advisor json (300 transactions)"
                ( whnf
                    ( either (const 0) (BS.length . renderExport [])
                        . advisorExport ExportJson emptyExportScope (Just AdvisorBlueReturn)
                        . historyState
                    )
                    many
                )
            , bench
                "all json (rich)"
                ( whnf
                    ( \h -> case projectTrace (txsOf h) of
                        Left _ -> 0
                        Right projection ->
                            either
                                (const 0)
                                (BS.length . renderExport [])
                                (allExport emptyExportScope (historyState h) projection)
                    )
                    rich
                )
            ]
        , bgroup
            "master"
            [ bench
                "close the primary office among 200"
                ( whnf
                    ( either (const ()) deepForce
                        . Office.decide
                            ( Office.CloseOffice
                                (officeIdOf 1)
                                (fromGregorian 2027 6 30)
                                (Just (officeIdOf 2))
                                (fromMaybe (error "reason") (either (const Nothing) Just (mkReason "移転")))
                            )
                    )
                    (offices 200)
                )
            , bench "check 200 offices" (whnf (length . Office.validateOffices) (offices 200))
            , bench
                "suggest journal templates among 500"
                ( whnf
                    (length . suggestJournalTemplates "term-49" (bookChart (historyState rich)))
                    (templates rich 500)
                )
            , bench
                "expand a journal template into a draft"
                ( whnf
                    ( \state -> case JournalTemplate.findAllJournalTemplates state of
                        template : _ ->
                            either
                                (const 0)
                                (length . show)
                                ( JournalTemplate.expandTemplate
                                    ( JournalTemplate.JournalTemplateContext
                                        (bookChart (historyState rich))
                                        (bookCounterparties (historyState rich))
                                    )
                                    (fromGregorian 2027 4 5)
                                    Nothing
                                    [(1, amount), (2, amount)]
                                    (fromMaybe (error "reason") (either (const Nothing) Just (mkReason "辞書から")))
                                    template
                                )
                        [] -> 0
                    )
                    (templates rich 1)
                )
            , bench
                "check the book (300 transactions)"
                (whnf (length . show . checkBook emptyCheckInputs) (historyState many))
            ]
        , bgroup
            "electronic"
            [ bench
                "search 400"
                ( whnf
                    (length . filter (Search.matches (Search.Search Nothing Nothing Nothing Nothing (Just "trade"))))
                    searchRows
                )
            ]
        , bgroup
            "evidence"
            [bench ("acquire " <> show n) (whnf (deepForce . acquired) n) | n <- evidenceSizes]
        , bgroup
            "retention"
            [ bench
                "every day of a year, every category (bundled rules)"
                ( whnf
                    ( \set ->
                        sum
                            [ length (retentionComponents (calculateRetention set (retentionOn year category base)))
                            | category <- [minBound .. maxBound]
                            , base <- [fromGregorian 2026 1 1 .. fromGregorian 2026 12 31]
                            ]
                    )
                    bundled
                )
            ]
        , bgroup
            "legal rule"
            [ bench
                "select from 1000 rules"
                ( whnf
                    ( \set ->
                        deepForce
                            [ selectRule set (ruleIdOf i) (Subject Nothing Nothing Nothing Nothing) (fromGregorian 2027 10 1)
                            | i <- [1 .. 1000]
                            ]
                    )
                    (rules 500)
                )
            , bench
                "adopt 500 known rules onto 20 sets"
                ( whnf
                    (either (const ()) deepForce . decide (AdoptRuleSet (rulesIn "again" [1 .. 500])))
                    adoptedTwenty
                )
            , bench
                "check a set of 1000 rules"
                ( whnf
                    ( either (const ()) deepForce
                        . mkRuleSet (fromMaybe (error "v") (mkRuleSetVersion "b"))
                        . ruleSetRules
                    )
                    (rules 500)
                )
            ]
        , bgroup
            "ipc"
            [ bench "encode announce" (whnf (BS.length . encodeToEngine) (Announce 42 (BS.replicate 32 7)))
            , bench
                "parse and render IPv6"
                (whnf (fmap (T.length . renderAddress) . parseAddress) "[2001:db8:0:0:1:0:0:1]:4433")
            ]
        , bgroup
            "actor"
            [ bench "register 200 actors with passkeys" (whnf (length . show . actorRegistry) 200)
            , bench "verify 200 approvals" (whnf verifyApprovals (actorRegistry 200))
            ]
        , bgroup
            "discovery lease"
            [ bench
                "decide among 256 leases"
                ( whnf
                    (length . show . Discovery.decideDiscovery benchNow 900 Nothing benchPeer benchScope)
                    benchLeases
                )
            , bench
                "narrow 1000 candidates"
                (whnf (length . Discovery.narrowed . Discovery.narrowCandidates benchWanted) benchCandidates)
            ]
        , bgroup
            "storage provider"
            [ bench
                "sign S3 request"
                ( whnf
                    (length . show . signRequest benchS3Config benchS3Credentials benchNow)
                    benchS3Request
                )
            , bench
                "parse HTTP response 64 KiB"
                (whnf (either (const 0) (BS.length . responseBody) . parseHttpResponse) benchHttpResponse)
            , bench
                "seal original 64 KiB"
                ( whnfIO
                    ( fmap
                        (maybe 0 BS.length)
                        ( sealOriginal
                            (1, BA.convert (BS.replicate 32 7))
                            (Id (fromWords 0 0 0 1))
                            (Id (fromWords 0 0 0 2))
                            (BS.replicate 65536 42)
                        )
                    )
                )
            , bench
                "open original 64 KiB"
                ( whnfIO
                    ( fmap
                        (maybe 0 BS.length)
                        ( openOriginal
                            (\_ -> pure (Just (BA.convert (BS.replicate 32 7))))
                            (Id (fromWords 0 0 0 1))
                            (Id (fromWords 0 0 0 2))
                            benchSealed
                        )
                    )
                )
            ]
        , bgroup
            "membership"
            [ bench
                "judge 200 members at their epoch"
                (whnf judgeMembers (membershipState 200))
            , bench
                "decide a revocation among 200 members"
                (whnf decideRevocation (membershipState 200))
            ]
        , bgroup
            "contract and deadline"
            [ bench
                "derive deadlines from 200 contracts (3 years)"
                ( whnf
                    ( length
                        . Deadline.deriveContractDeadlines
                            (fromGregorian 2026 1 1)
                            (fromGregorian 2028 12 31)
                    )
                    (contracts 200)
                )
            , bench
                "loan schedules (200 loans of 360 payments, one change each)"
                (whnf (sum . map (either length length . ScheduleView.viewLines) . uncurry loanSchedules) (loans 200))
            , bench
                "derive tax deadlines with holiday deferral (10 rules, 20 periods)"
                ( whnf
                    ( length
                        . Deadline.deriveTaxDeadlines
                            (fromGregorian 2024 1 1)
                            (fromGregorian 2045 12 31)
                            taxDeadlineRules
                    )
                    taxProfiles
                )
            , bench
                "wrap a long notice at 80 columns"
                (whnf (sum . map T.length . wrapLine 80) (T.replicate 200 "会計処理の選択肢、"))
            ]
        , bgroup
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


-- | 利用者 n 人（先頭が Owner）と、各人のパスキー一つ。Epoch は操作ごとに進める。
actorRegistry :: Int -> Actor.ActorRegistry
actorRegistry n = foldl' step (Actor.emptyRegistry actorOrg) (zip [0 ..] (concatMap commands [1 .. n]))
    where
        commands i =
            [ Actor.RegisterActor
                (actorOf i)
                (T.pack ("actor " <> show i))
                (if i == 1 then Actor.Owner else Actor.Member)
            , Actor.AddCredential (actorOf i) (Actor.NewCredential (credentialOf i) (publicKeyOf i) "phone")
            ]
        step reg (e, cmd) =
            let
                context = (actorContext (Epoch e)) {Actor.ctxProofs = proofsFor cmd}
            in
                either (const reg) (foldl' (flip (Actor.applyEvent (Epoch e))) reg) (Actor.decide context cmd reg)
        proofsFor = \case
            Actor.AddCredential _ new ->
                [ PasskeyAssertion
                    actorOrg
                    (Actor.newCredentialKey new)
                    actorProofDigest
                    True
                    (evidenceOf' (Actor.newCredentialId new))
                ]
            _ -> []


verifyApprovals :: Actor.ActorRegistry -> Int
verifyApprovals reg =
    length
        [ ()
        | i <- [1 .. 200]
        , let
            digest = sha256Text ("tx-" <> T.show i)
        , Right _ <-
            [ Actor.verifyApproval
                reg
                (Epoch 1000)
                digest
                (actorOf i)
                (PasskeyAssertion actorOrg (publicKeyOf i) digest True (evidenceOf' (credentialOf i)))
            ]
        ]


actorOrg :: Actor.OrganizationId
actorOrg = Id (fromWords 1 2 3 4)


actorOf :: Int -> Actor.ActorId
actorOf i = Id (fromWords 9 9 9 (fromIntegral i))


credentialOf :: Int -> Actor.CredentialId
credentialOf i = fromMaybe (error "bench credential") (Actor.mkCredentialId (BC.pack (show i)))


publicKeyOf :: Int -> Actor.PasskeyPublicKey
publicKeyOf i =
    fromMaybe
        (error "bench key")
        (Actor.mkPasskeyPublicKey (BS.cons 4 (BS.replicate 64 (fromIntegral i))))


evidenceOf' :: Actor.CredentialId -> Actor.PasskeyEvidence
evidenceOf' c = Actor.PasskeyEvidence c "authData" "clientData" "signature"


actorProofDigest :: Digest 'CredentialProofPurpose
actorProofDigest = sha256Text "bench proof"


actorContext :: Epoch -> Actor.ActorContext
actorContext e =
    Actor.ActorContext {
        Actor.ctxBook = Id (fromWords 5 6 7 8)
        , Actor.ctxPeer = Id (fromWords 5 6 7 9)
        , Actor.ctxEpoch = e
        , Actor.ctxRecordedAt = UTCTime (fromGregorian 2026 12 11) 0
        , Actor.ctxApproval = Nothing
        , Actor.ctxRootSigned = False
        , Actor.ctxProofDigest = actorProofDigest
        , Actor.ctxProofs = []
        , Actor.ctxDraft = False
        }


-- | 月払いの契約 n 件（期限の導出の計測用）。
contracts :: Int -> [Contract.Contract]
contracts n =
    Contract.findAllContracts $
        foldl'
            Contract.applyEvent
            Contract.emptyContracts
            [ Contract.ContractRegistered
                (Id (fromWords 7 7 7 (fromIntegral i)))
                Contract.ContractInput {
                    Contract.contractTitle = "契約" <> T.show i
                    , Contract.contractKind = Contract.LeaseContract
                    , Contract.contractCounterparty = Nothing
                    , Contract.contractStartsOn = fromGregorian 2026 4 1
                    , Contract.contractEndsOn = Just (fromGregorian 2028 3 31)
                    , Contract.contractRenewal = Contract.AutoRenewal 24
                    , Contract.contractNoticeDays = 90
                    , Contract.contractPayment =
                        Just
                            ( Contract.PaymentTerms
                                (Money JPY 120000)
                                (Contract.BillingCycle 1)
                                (fromGregorian 2026 4 30)
                            )
                    , Contract.contractNote = Nothing
                    }
            | i <- [1 .. n]
            ]


tableRows :: [[T.Text]]
tableRows =
    [ ["JE-" <> T.show (i * 7919), "2026-04-01", "摘要" <> T.show i, "1,234,567"]
    | i <- [1 .. 10000 :: Int]
    ]


loanSchedules :: [(TxHeader, [DomainEvent])] -> BookState -> [ScheduleView.ScheduleView]
loanSchedules = ScheduleView.scheduleViews (fromGregorian 2030 1 1) Nothing


-- | 30 年・毎月払いの貸付 n 件。途中で一度だけ利率を変える。
loans :: Int -> ([(TxHeader, [DomainEvent])], BookState)
loans n = (history, foldl' BookState.applyEvent emptyBookState (concatMap snd history))
    where
        history = [(header i, recorded i) | i <- [1 .. n]]
        header i =
            TxHeader
                (Id (uuidOf 0))
                (Id (uuidOf i))
                (if i == 1 then Genesis else Follows (Id (uuidOf (i - 1))))
                (declaredUser "owner")
                (UTCTime (fromGregorian 2027 1 1) 0)
        yenOf = fromMaybe amount . either (const Nothing) Just . mkPositive . Money JPY
        recorded i =
            let
                contract = Id (fromWords 7 7 7 (fromIntegral i))
            in
                map ContractEvent $
                    [ Contract.ContractRegistered
                        contract
                        Contract.ContractInput {
                            Contract.contractTitle = "貸付" <> T.show i
                            , Contract.contractKind = Contract.LoanContract
                            , Contract.contractCounterparty = Nothing
                            , Contract.contractStartsOn = fromGregorian 2026 1 31
                            , Contract.contractEndsOn = Nothing
                            , Contract.contractRenewal = Contract.NoRenewal
                            , Contract.contractNoticeDays = 0
                            , Contract.contractPayment = Nothing
                            , Contract.contractNote = Nothing
                            }
                    , Contract.ContractTermsAgreed contract terms
                    ]
                        <> [ Contract.ContractTermsAmended
                                contract
                                (fromGregorian 2031 1 31)
                                (Schedule.ChangeRate (1 / 40))
                                reason
                           | Right reason <- [mkReason "見直し"]
                           ]
        terms =
            Schedule.FinancingTerms {
                Schedule.side = Schedule.Lent
                , Schedule.opening = Schedule.AtInception (fromGregorian 2026 1 31) (yenOf 36000000)
                , Schedule.rates = (fromGregorian 2026 1 31, 3 / 100) :| []
                , Schedule.repayment = Schedule.LevelPrincipal (yenOf 100000)
                , Schedule.dueDates =
                    Schedule.DueDateRule (fromGregorian 2026 2 28) Schedule.EndOfMonth 1 360 Schedule.NextBusinessDay
                , Schedule.interest =
                    Schedule.InterestConvention
                        (Schedule.Daily Schedule.OverActualYear Schedule.ExcludeFirstDay Schedule.CountToMovedDate)
                        Schedule.InArrears
                        Down
                }


-- | 端末 n 台の組織（先頭が Owner）。登録はイベントの適用で組み立てる。
membershipState :: Int -> Membership.MembershipState
membershipState n =
    foldl'
        Membership.applyEvent
        ( Membership.applyEvent
            Membership.emptyMembership
            ( Membership.OrganizationCreated
                (Id (fromWords 1 2 3 4))
                (keyOf 250)
                (peerOf (0 :: Int))
                (signingOf (0 :: Int))
                (exchangeOf (0 :: Int))
            )
        )
        [ Membership.PeerAdded
            (Id (fromWords 5 6 7 (fromIntegral i)))
            (peerOf i)
            (signingOf i)
            (exchangeOf i)
            Membership.Bookkeeper
        | i <- [1 .. n]
        ]
    where
        peerOf i = Id (fromWords 9 10 11 (fromIntegral i))
        keyOf i =
            fromMaybe (error "bench root key") (Membership.mkOrganizationRootKey (BS.replicate 32 i))
        signingOf i =
            fromMaybe
                (error "bench signing key")
                (Membership.mkMemberSigningKey (BS.pack (replicate 31 1 <> [fromIntegral i])))
        exchangeOf i =
            fromMaybe
                (error "bench exchange key")
                (Membership.mkMemberExchangeKey (BS.pack (replicate 31 2 <> [fromIntegral i])))


judgeMembers :: Membership.MembershipState -> Int
judgeMembers state =
    length
        [ ()
        | i <- [1 .. 200 :: Int]
        , Membership.hasPermissionAt
            (Id (fromWords 9 10 11 (fromIntegral i)))
            Membership.WriteAccounting
            (Membership.membershipEpoch state)
            state
        ]


decideRevocation :: Membership.MembershipState -> Int
decideRevocation state =
    either
        length
        length
        ( Membership.decide
            (Membership.MembershipContext (Id (fromWords 9 10 11 0)) (UTCTime (fromGregorian 2027 1 1) 0) False)
            ( Membership.RevokePeer
                (Id (fromWords 9 10 11 200))
                (either (error "bench reason") id (mkReason "bench"))
                2
            )
            state
        )


benchNow :: UTCTime
benchNow = UTCTime (fromGregorian 2026 12 11) 0


benchPeer :: Id 'KPeer
benchPeer = Id (fromWords 1 1 1 1)


benchScope :: Discovery.LeaseScope
benchScope =
    Discovery.LeaseScope
        (Id (fromWords 1 2 3 4))
        (Id (fromWords 5 6 7 8))
        (Id (fromWords 9 10 11 12))


benchLeases :: [Discovery.DiscoveryLease]
benchLeases =
    [ lease
    | i <- [1 .. 256 :: Int]
    , Just lease <-
        [ Discovery.mkDiscoveryLease
            benchScope
            (Id (fromWords 2 2 2 (fromIntegral i)))
            (fromIntegral i)
            benchNow
            (UTCTime (fromGregorian 2026 12 11) 3600)
        ]
    ]


benchWanted :: Discovery.WantedOriginal
benchWanted =
    Discovery.WantedOriginal
        (Just 4096)
        (Just "application/pdf")
        (Just "abcd")
        (hashContent "bench original")


benchCandidates :: [Discovery.Candidate]
benchCandidates =
    [ Discovery.Candidate
        ("file-" <> T.show i)
        (Just (fromIntegral i))
        (Just "application/pdf")
        (Just "abcd")
        Nothing
        (i == 4096)
        True
    | i <- [1 .. 1000 :: Int]
    ]


benchTraining :: [Forecast.SettlementObservation]
benchTraining =
    [ Forecast.SettlementObservation
        "bench"
        Nothing
        100000
        (10 + i `mod` 50)
        (i `mod` 5 /= 0)
        [fromIntegral (i `mod` 2)]
    | i <- [1 .. 1000 :: Int]
    ]


benchForecastItems :: [Forecast.ForecastItem]
benchForecastItems =
    [ Forecast.ForecastItem "bench" (100000 * fromIntegral i) 10 2 [0] Nothing
    | i <- [1 .. 20 :: Int]
    ]


-- | 同梱の期限規則と同じ形の規則（ベンチ用）。
taxDeadlineRules :: [Deadline.DeadlineRule]
taxDeadlineRules =
    [ Deadline.DeadlineRule {
        Deadline.ruleKey = "bench." <> T.show i
        , Deadline.ruleTitle = "申告"
        , Deadline.ruleCategory = Deadline.TaxFiling
        , Deadline.ruleTaxpayers = []
        , Deadline.ruleConsumptionTax = Nothing
        , Deadline.ruleOffset = Deadline.FixedDayAfterPeriodEnd 3 15
        , Deadline.ruleUseFilingExtension = False
        , Deadline.ruleDeferOnHoliday = True
        , Deadline.ruleNote = Nothing
        , Deadline.ruleBasis = Nothing
        , Deadline.ruleVersionNumber = Just 1
        , Deadline.ruleReview = Nothing
        }
    | i <- [1 .. 10 :: Int]
    ]


taxProfiles :: [PeriodProfile]
taxProfiles =
    [maybe (error "profile") id (individualProfile y) | y <- [2024 .. 2043]]
