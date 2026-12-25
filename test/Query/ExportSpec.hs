{- | 外部形式への出力（設計書 10.4、FR-EXP-001〜006・FR-INT-003）。

仕訳・確定報告・追跡情報・帳簿全体を、範囲と科目・取引先のフィルタ付きで
構造化された値として取り出せること、金額が最小通貨単位の文字列であること、
外部形式で落ちる情報が欠落として明示されることを検証する。
-}
module Query.ExportSpec (spec) where

import Data.Data (Data, constrFields, gmapQ, toConstr)
import Data.Foldable (toList, traverse_)
import Data.List (sort)
import Data.Map.Strict (Map)
import Data.Maybe (fromMaybe, isJust)
import Data.Set (Set)
import Data.Text (Text)
import Data.Time.Calendar (Day, fromGregorian)
import Test.Hspec

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T
import Data.UUID.Types qualified as UUID

import Domain.Actor.Registry (PasskeyEvidence (..), mkCredentialId)
import Domain.Book
    ( BookState
    , applyEvent
    , bookChart
    , bookCounterparties
    , bookLedger
    , bookReports
    , emptyBookState
    )
import Domain.Book.Account
    ( Side (..)
    , accountId
    , findAccountByCode
    , parent
    )
import Domain.Event (DomainEvent (..))
import Domain.Ledger.Journal
    ( DraftInput (..)
    , EntryKind (..)
    , JournalEvent (..)
    , LineInput (..)
    , Origin (..)
    , createDraftEntry
    , entryId
    , findPostedEntries
    )
import Domain.Management.Tags (emptyLineTags)
import Domain.Master.Counterparty (counterpartyId, findAllCounterparties)
import Domain.Reporting (allReports, finalizedId)
import Domain.Shared.Id (Id (..))
import Domain.Shared.Money (Currency (JPY), Money (..), mkPositive)
import Domain.Shared.Reason (mkReason)
import Domain.Shared.Ref (EntityRef (..))
import Domain.Taxpayer (Filing (..), PeriodProfile (..), TaxpayerEvent (..), TaxpayerInput (..))
import Query.Export
import Query.Export.Classification (recordClassification)
import Query.Traceability (NodeRef (..), TraceProjection, projectTrace)
import Support.AppFixtures (Scenario (..), scenario)
import Support.Fixtures
    ( expectJust
    , mkId
    )
import Support.History (History (..), richHistory)
import Support.Platform (runBeancount, runHledger)
import Support.TaxpayerFixtures (individualProfile)
import Support.TypeWalk


field :: Text -> ExportValue -> Maybe ExportValue
field key = \case
    ValueObject pairs -> lookup key pairs
    _ -> Nothing


textField :: Text -> ExportValue -> Maybe Text
textField key value = case field key value of
    Just (ValueText text) -> Just text
    _ -> Nothing


listField :: Text -> ExportValue -> [ExportValue]
listField key value = case field key value of
    Just (ValueList values) -> values
    _ -> []


-- | 値の中で、その欄名に付いた文字列をすべて集める（入れ子の深さによらない）。
texts :: Text -> ExportValue -> [Text]
texts key = \case
    ValueObject pairs -> concat [here k v <> texts key v | (k, v) <- pairs]
    ValueList values -> concatMap (texts key) values
    _ -> []
    where
        here k = \case
            ValueText t | k == key -> [t]
            _ -> []


-- | 分類表にない記録の型（表にない型は出さないことを確かめる）
newtype Unlisted = Unlisted Text
    deriving stock Data


{- | 出すと決めた集約から型を辿り、記録の型ごとに 'recordValue' が分類表で引く欄名（欄名のない構成子は構成子名）を集める。
辿れなかった型も返す。
-}
reachableFields :: BookState -> IO (Map String (Set String), [String])
reachableFields state = do
    (shapes, unwalked) <-
        reachableShapes
            [ sample
            | (name, sample) <- zip (constrFields (toConstr state)) (gmapQ Sample state)
            , lookup name aggregateClassification == Just ExportAggregate
            ]
    pure
        (Map.fromListWith Set.union [(shapeType s, Set.fromList (shapeKeys s)) | s <- shapes], unwalked)


-- | 確定仕訳を足した帳簿（会計日・摘要・明細（科目コード・貸借・金額・メモ））。
withPosted :: [(Day, Text, [(Text, Side, Integer, Maybe Text)])] -> BookState -> IO BookState
withPosted entries state = foldl' applyEvent state . concat <$> traverse posted (zip [100 ..] entries)
    where
        posted (n, (date, title, lines')) = do
            inputs <- traverse toLine lines'
            why <- expectRight (mkReason "テストの仕訳")
            let
                entry = Id (UUID.fromWords 0 0 0 n)
            draft <-
                expectRight
                    (createDraftEntry entry (DraftInput Regular date title inputs (Manual why) Nothing Nothing))
            pure [JournalEvent (JournalDrafted draft), JournalEvent (JournalPosted entry)]
        toLine (accountCode, side, amount, memo) = do
            account <-
                expectJust ("account " <> T.unpack accountCode) (findAccountByCode accountCode (bookChart state))
            value <- expectRight (mkPositive (Money JPY amount))
            pure (LineInput (accountId account) Nothing side value Nothing Nothing memo Nothing emptyLineTags)


-- | 出資・前年の利益・当年の利益と費用のある帳簿。資産は 1,000,000＋300,000＋500,000−40,000。
withEquity :: IO BookState
withEquity = do
    sc <- scenario
    withPosted
        [
            ( fromGregorian 2026 5 1
            , "設立時の出資"
            , [("1012", Debit, 1000000, Nothing), ("3001", Credit, 1000000, Nothing)]
            )
        ,
            ( fromGregorian 2026 9 1
            , "前年の売上"
            , [("1012", Debit, 300000, Nothing), ("4001", Credit, 300000, Nothing)]
            )
        ,
            ( fromGregorian 2027 4 1
            , "当年の売上"
            , [("1021", Debit, 500000, Nothing), ("4001", Credit, 500000, Nothing)]
            )
        ,
            ( fromGregorian 2027 5 1
            , "当年の通信費"
            , [("5105", Debit, 40000, Nothing), ("1012", Credit, 40000, Nothing)]
            )
        ,
            ( fromGregorian 2027 6 1
            , "増資"
            , [("1012", Debit, 200000, Nothing), ("3001", Credit, 200000, Nothing)]
            )
        ]
        (scState sc)


year2027 :: ExportScope
year2027 =
    emptyExportScope {
        scopeFrom = Just (fromGregorian 2027 1 1)
        , scopeTo = Just (fromGregorian 2027 12 31)
        }


-- | その書類の数字を、項目キーから引けるようにして返す。
advisorFiguresOf
    :: AdvisorDocument -> ExportScope -> BookState -> IO (ExportDocument, Map Text ExportValue)
advisorFiguresOf kind scope state = do
    document <- expectRight (advisorExport ExportJson scope (Just kind) state)
    json <- maybe (fail "no json") pure (documentJson document)
    pure
        ( document
        , Map.fromList [(key, f) | f <- listField "figures" json, Just key <- [textField "figure_key" f]]
        )


codes :: ExportDocument -> [Text]
codes = map omissionCode . documentOmissions


expectRight :: Show e => Either e a -> IO a
expectRight = either (fail . show) pure


projectionOf :: History -> IO TraceProjection
projectionOf history =
    expectRight (projectTrace [(header, toList events) | (header, events) <- historyTxs history])


spec :: Spec
spec = do
    describe "FR-EXP-002 仕訳の出力" do
        it "exports every line with account, side, amount, currency, description and origin ids" do
            sc <- scenario
            document <- expectRight (journalExport ExportCsv emptyExportScope (scState sc))
            table <- maybe (fail "no table") pure (documentTable document)
            documentRows document `shouldBe` Just 4
            tableColumns table
                `shouldSatisfy` \columns ->
                    all
                        (`elem` columns)
                        [ "journal_id"
                        , "line_no"
                        , "accounting_date"
                        , "account_code"
                        , "account_name"
                        , "side_label"
                        , "amount_minor"
                        , "currency"
                        , "description"
                        , "counterparty_id"
                        , "counterparty_name"
                        , "decision_ids"
                        , "fact_ids"
                        , "evidence_ids"
                        ]
            let
                -- 列がなければ、どの期待とも一致しない値にする
                cell name row = fromMaybe (ValueText "<no such column>") (lookup name (zip (tableColumns table) row))
                amounts = map (cell "amount_minor") (tableRows table)
                sides = map (cell "side_label") (tableRows table)
                descriptions = map (cell "description") (tableRows table)
            amounts
                `shouldBe` map
                    ValueText
                    ["100000", "100000", "60000", "60000"]
            sides
                `shouldBe` map
                    ValueText
                    ["借方", "貸方", "借方", "貸方"]
            descriptions
                `shouldSatisfy` all
                    (`elem` [ValueText "機材の購入", ValueText "未払金の支払"])
            map (cell "currency") (tableRows table)
                `shouldBe` replicate 4 (ValueText "JPY")
            -- 由来の識別子（判断・事実）が空でない
            map (cell "decision_ids") (tableRows table)
                `shouldSatisfy` all (/= ValueText "")
            map (cell "fact_ids") (tableRows table)
                `shouldSatisfy` all (/= ValueText "")
            -- 人間向けCSV：日本語列名・借方/貸方金額・税区分・証憑・要確認・根拠・導出方法
            tableHeaders table
                `shouldSatisfy` \headers ->
                    all
                        (`elem` headers)
                        [ "会計日"
                        , "勘定科目名"
                        , "借方金額（円）"
                        , "貸方金額（円）"
                        , "消費税区分"
                        , "証憑ファイル名"
                        , "要確認"
                        , "根拠"
                        , "導出方法"
                        ]
            map (cell "debit_amount_yen") (tableRows table)
                `shouldBe` map ValueText ["100000", "", "60000", ""]
            map (cell "credit_amount_yen") (tableRows table)
                `shouldBe` map ValueText ["", "100000", "", "60000"]
            map (cell "derivation") (tableRows table)
                `shouldSatisfy` all (/= ValueText "")

        it "FR-INT-003 FR-EXP-006 marks the JSON envelope as a plaintext copy and lists omissions" do
            sc <- scenario
            document <- expectRight (journalExport ExportJson emptyExportScope (scState sc))
            json <- maybe (fail "no json") pure (documentJson document)
            textField "format" json `shouldBe` Just "owl-export/1"
            textField "kind" json `shouldBe` Just "journal"
            field "copy_not_original" json `shouldBe` Just (ValueBool True)
            field "encrypted" json `shouldBe` Just (ValueBool False)
            let
                rows = listField "rows" json
            length rows `shouldBe` 4
            map (textField "amount_minor") rows
                `shouldBe` map Just ["100000", "100000", "60000", "60000"]
            -- 金額は JSON 数値でなく文字列（精度を失わない）
            map (field "amount_minor") rows
                `shouldSatisfy` all \case
                    Just (ValueText _) -> True
                    _ -> False
            codes document `shouldContain` ["evidence-originals"]
            csv <- expectRight (journalExport ExportCsv emptyExportScope (scState sc))
            codes csv `shouldContain` ["decision-rationale", "relations"]

        it "FR-EXP-005 filters by accounting date range, account (with descendants) and counterparty" do
            sc <- scenario
            let
                state = scState sc
                chart = bookChart state
                accountOf code = accountId <$> findAccountByCode code chart
            ranged <-
                expectRight
                    ( journalExport
                        ExportCsv
                        emptyExportScope {
                            scopeFrom = Just (fromGregorian 2027 2 11)
                            , scopeTo = Just (fromGregorian 2027 2 28)
                            }
                        state
                    )
            documentRows ranged `shouldBe` Just 2
            payable <- maybe (fail "no 2012") pure (accountOf "2012")
            byAccount <-
                expectRight
                    (journalExport ExportCsv emptyExportScope {scopeAccount = Just payable} state)
            documentRows byAccount `shouldBe` Just 2
            -- 親科目で絞ると子孫の明細も含む
            parentId <-
                maybe (fail "no parent") pure (findAccountByCode "2012" chart >>= parent)
            byParent <-
                expectRight
                    (journalExport ExportCsv emptyExportScope {scopeAccount = Just parentId} state)
            documentRows byParent `shouldSatisfy` maybe False (>= 2)
            counterparties <- pure (findAllCounterparties (bookCounterparties state))
            case counterparties of
                [] -> expectationFailure "no counterparty in scenario"
                first : _ -> do
                    byCounterparty <-
                        expectRight
                            ( journalExport
                                ExportCsv
                                emptyExportScope {
                                    scopeCounterparty = Just (counterpartyId first)
                                    }
                                state
                            )
                    documentRows byCounterparty `shouldSatisfy` maybe False (> 0)
                    documentRows byCounterparty `shouldSatisfy` maybe False (<= 4)

        it "keeps drafts, marked as drafts, instead of silently dropping them" do
            sc <- scenario
            let
                state = scState sc
                chart = bookChart state
                debit = accountId <$> findAccountByCode "1111" chart
                credit = accountId <$> findAccountByCode "2012" chart
                positive = either (const Nothing) Just (mkPositive (Money JPY 5000))
                reason = either (const Nothing) Just (mkReason "下書きの確認")
            case (debit, credit, positive, reason) of
                (Just d, Just c, Just amount, Just why) -> do
                    draft <-
                        expectRight
                            ( createDraftEntry
                                (Id (UUID.fromWords 0 0 0 77))
                                DraftInput {
                                    diKind = Regular
                                    , diDate = fromGregorian 2027 3 1
                                    , diDescription = "下書き仕訳"
                                    , diLines =
                                        [ LineInput d Nothing Debit amount Nothing Nothing Nothing Nothing emptyLineTags
                                        , LineInput c Nothing Credit amount Nothing Nothing Nothing Nothing emptyLineTags
                                        ]
                                    , diOrigin = Manual why
                                    , diPostingKey = Nothing
                                    , diReversal = Nothing
                                    }
                            )
                    let
                        withDraft = applyEvent state (JournalEvent (JournalDrafted draft))
                    document <- expectRight (journalExport ExportJson emptyExportScope withDraft)
                    json <- maybe (fail "no json") pure (documentJson document)
                    let
                        rows = listField "rows" json
                        statuses = map (textField "entry_status") rows
                    length rows `shouldBe` 6
                    statuses `shouldContain` [Just "draft"]
                    statuses `shouldContain` [Just "posted"]
                _ -> expectationFailure "fixture accounts are missing"

        it "rejects the text format for journals" do
            sc <- scenario
            journalExport ExportText emptyExportScope (scState sc)
                `shouldBe` Left (UnsupportedExportFormat ExportText)

    describe "FR-EXP-003 財務情報の出力" do
        it "exports finalized reports with header metadata and figure rows" do
            history <- richHistory
            let
                state = historyState history
            document <- expectRight (reportExport ExportJson emptyExportScope Nothing state)
            json <- maybe (fail "no json") pure (documentJson document)
            let
                reports = listField "reports" json
            length reports `shouldSatisfy` (>= 1)
            case reports of
                [] -> expectationFailure "no report"
                report : _ -> do
                    textField "kind" report `shouldBe` Just "trial-balance"
                    isJust (textField "title" report) `shouldBe` True
                    isJust (textField "status" report) `shouldBe` True
                    isJust (field "range" report) `shouldBe` True
                    isJust (field "policies" report) `shouldBe` True
                    listField "limitations" report `shouldSatisfy` (not . null)
                    listField "figures" report `shouldSatisfy` (not . null)
                    map (textField "amount_minor") (listField "figures" report)
                        `shouldSatisfy` all isJust
            documentRows document `shouldSatisfy` maybe False (> 0)

        it "exports one specified report as CSV and as text" do
            history <- richHistory
            let
                state = historyState history
            case allReports (bookReports state) of
                [] -> expectationFailure "no finalized report in rich history"
                finalized : _ -> do
                    let
                        reportId = finalizedId finalized
                    csv <-
                        expectRight
                            (reportExport ExportCsv emptyExportScope (Just reportId) state)
                    table <- maybe (fail "no table") pure (documentTable csv)
                    tableColumns table
                        `shouldSatisfy` \columns ->
                            all
                                (`elem` columns)
                                ["report_id", "figure_key", "label", "amount_minor", "currency"]
                    documentRows csv `shouldSatisfy` maybe False (> 0)
                    codes csv `shouldContain` ["figure-contributions"]
                    text <-
                        expectRight
                            (reportExport ExportText emptyExportScope (Just reportId) state)
                    body <- maybe (fail "no text") pure (documentText text)
                    body `shouldSatisfy` T.isInfixOf "trial-balance"

        it "FR-EXP-005 refuses a specified report outside the range and an empty selection" do
            history <- richHistory
            let
                state = historyState history
                past =
                    emptyExportScope {
                        scopeFrom = Just (fromGregorian 2020 1 1)
                        , scopeTo = Just (fromGregorian 2020 12 31)
                        }
            case allReports (bookReports state) of
                [] -> expectationFailure "no finalized report in rich history"
                finalized : _ -> do
                    reportExport ExportCsv past (Just (finalizedId finalized)) state
                        `shouldBe` Left (ReportNotInScope (finalizedId finalized))
                    reportExport ExportCsv past Nothing state
                        `shouldBe` Left NoFinalizedReport

        it "reports no finalized report instead of an empty file" do
            sc <- scenario
            reportExport ExportCsv emptyExportScope Nothing (scState sc)
                `shouldBe` Left NoFinalizedReport

    describe "FR-EXP-004 追跡情報の出力" do
        it "exports nodes and relations with kinds, amounts and recording transactions" do
            history <- richHistory
            projection <- projectionOf history
            let
                document = traceExport emptyExportScope Nothing projection
            json <- maybe (fail "no json") pure (documentJson document)
            textField "kind" json `shouldBe` Just "trace"
            let
                nodes = listField "nodes" json
                edges = listField "edges" json
            nodes `shouldSatisfy` (not . null)
            edges `shouldSatisfy` (not . null)
            map (textField "kind") nodes `shouldSatisfy` all isJust
            map (textField "relation") edges `shouldSatisfy` all isJust
            map (textField "from") edges `shouldSatisfy` all isJust
            map (textField "to") edges `shouldSatisfy` all isJust
            codes document `shouldContain` ["evidence-originals"]
            -- 辿りは節点と辺からなる文書で、記録の件数を数えない
            documentRows document `shouldBe` Nothing

        it "scopes the graph to the records reachable from one node" do
            history <- richHistory
            projection <- projectionOf history
            let
                whole = traceExport emptyExportScope Nothing projection
                entries = findPostedEntries (bookLedger (historyState history))
            case entries of
                [] -> expectationFailure "no posted entry in rich history"
                entry : _ -> do
                    let
                        scoped =
                            traceExport
                                emptyExportScope
                                (Just (EntityNode (RefJournal (entryId entry))))
                                projection
                    json <- maybe (fail "no json") pure (documentJson scoped)
                    let
                        nodes = listField "nodes" json
                        displays = map (textField "display_id") nodes
                    nodes `shouldSatisfy` (not . null)
                    displays `shouldSatisfy` any isJust
                    wholeNodes <- maybe (fail "no json") (pure . listField "nodes") (documentJson whole)
                    length nodes `shouldSatisfy` (< length wholeNodes)

    describe "FR-EXP-001 帳簿全体の出力" do
        it
            "classifies every field of the book state, so a new aggregate is not exported until it is decided"
            do
                sort (map fst aggregateClassification) `shouldBe` sort (constrFields (toConstr emptyBookState))
        it
            "classifies every record type and field reachable from the exported aggregates, and nothing that is gone"
            do
                (reachable, unwalked) <- reachableFields emptyBookState
                unwalked `shouldBe` []
                Map.size reachable `shouldSatisfy` (> 100)
                reachable `shouldBe` Map.map Map.keysSet recordClassification
        it "withholds a record type that is not classified, and names it as an omission" do
            recordValue (Unlisted "secret")
                `shouldBe` (ValueObject [("withheld", ValueBool True)], Set.singleton OmissionUnclassifiedFields)
        it "withholds passkey signatures and names them as authentication material" do
            credential <- expectJust "credential id" (mkCredentialId "cred")
            let
                (value, omitted) = recordValue (PasskeyEvidence credential "authenticator" "client" "signature")
            omitted `shouldBe` Set.singleton OmissionAuthenticationMaterial
            -- 署名・認証器のデータ・クライアントのデータと、どのパスキーかも出さない
            value `shouldBe` ValueObject []
        it "exports journal, masters, reports, evidence metadata and relations in one document" do
            history <- richHistory
            projection <- projectionOf history
            document <-
                expectRight (allExport emptyExportScope (historyState history) projection)
            json <- maybe (fail "no json") pure (documentJson document)
            textField "kind" json `shouldBe` Just "all"
            field "copy_not_original" json `shouldBe` Just (ValueBool True)
            -- 複数の節からなる文書は、一つの件数で表さない（仕訳の明細の数を「行」と見せない）
            documentRows document `shouldBe` Nothing
            listField "journal" json `shouldSatisfy` (not . null)
            listField "accounts" json `shouldSatisfy` (not . null)
            listField "counterparties" json `shouldSatisfy` (not . null)
            listField "reports" json `shouldSatisfy` (not . null)
            listField "evidence" json `shouldSatisfy` (not . null)
            isJust (field "trace" json) `shouldBe` True
            -- "aggregates" には、出すと決めた欄だけが、欠けずに入る
            let
                aggregates = fromMaybe ValueNull (field "aggregates" json)
                exported =
                    [ fromMaybe key (T.stripSuffix "State" key)
                    | (name, ExportAggregate) <- aggregateClassification
                    , let
                        key = T.pack name
                    ]
                present = case aggregates of
                    ValueObject pairs -> map fst pairs
                    _ -> []
            length exported `shouldSatisfy` (> 25)
            sort present `shouldBe` sort exported
            -- 原本の保存先（封をした所在・保管者）は出さず、欠落として示す
            field "storage" aggregates `shouldBe` Nothing
            codes document `shouldContain` ["storage-locations"]
            codes document `shouldNotContain` ["unclassified-aggregates"]
            codes document `shouldNotContain` ["unclassified-fields"]
            traverse_
                (\key -> (key, isJust (field key aggregates)) `shouldBe` (key, True))
                [ "policy"
                , "fact"
                , "decision"
                , "legalRule"
                , "ingestion"
                , "closing"
                , "tax"
                , "label"
                , "taxpayer"
                , "membership"
                , "transactions"
                ]
            -- 証憑の所在を含む状態は、抜き出した節（所在を除く）だけで出す
            field "evidence" aggregates `shouldBe` Nothing
            -- 記録の欄名は型から取る
            texts "appliedOn" (fromMaybe ValueNull (field "clearing" aggregates)) `shouldSatisfy` (not . null)
            -- 証憑の原本は欠落として明示し、他の集約・記録の内容はもう欠落にしない
            codes document `shouldContain` ["evidence-originals"]
            codes document `shouldNotContain` ["other-aggregates"]
            codes document `shouldNotContain` ["record-details"]
            -- 文書の全体を評価しても落ちない（鍵のバイト列・文字など、代数的でない欄を含む）
            length (show json) `shouldSatisfy` (> 0)
            -- 構成員の公開鍵は 16 進の文字列で示す
            let
                keys = texts "memberSigningKey" (fromMaybe ValueNull (field "membership" aggregates))
                isHex t = not (T.null t) && even (T.length t) && T.all (`elem` ("0123456789abcdef" :: String)) t
            keys `shouldSatisfy` (not . null)
            keys `shouldSatisfy` all isHex
            -- 証憑の所在（保存先のパス）は出さない
            map (field "location") (listField "evidence" json)
                `shouldBe` replicate (length (listField "evidence" json)) Nothing

    describe "FR-INS-005 完全な税務調査向けの出力" do
        it
            "includes accounting records, decisions, tax and preservation assessments, corrections and the audit trail"
            do
                history <- richHistory
                projection <- projectionOf history
                document <-
                    expectRight
                        (inspectionExport ExportJson emptyExportScope (historyState history) projection)
                json <- maybe (fail "no json") pure (documentJson document)
                textField "kind" json `shouldBe` Just "inspection"
                field "copy_not_original" json `shouldBe` Just (ValueBool True)
                field "encrypted" json `shouldBe` Just (ValueBool False)
                listField "journal" json `shouldSatisfy` (not . null)
                listField "decisions" json `shouldSatisfy` (not . null)
                isJust (field "tax" json) `shouldBe` True
                isJust (field "preservation" json) `shouldBe` True
                isJust (field "taxpayer" json) `shouldBe` True
                listField "legal_rules" json `shouldSatisfy` (not . null)
                -- 訂正・取消の履歴と監査の証跡（関係・記録 Tx）
                isJust (field "corrections" json) `shouldBe` True
                isJust (field "audit_trail" json) `shouldBe` True
                isJust (field "needs_review" json) `shouldBe` True
                -- 原本そのものは含めず、欠落として明示する（原本は compliance export）
                codes document `shouldContain` ["evidence-originals"]
                codes document `shouldNotContain` ["other-aggregates"]
                map (field "location") (listField "evidence" json)
                    `shouldBe` replicate (length (listField "evidence" json)) Nothing
        it "includes assets, clearings, reconciliations, contracts and members like the whole-book export" do
            history <- richHistory
            projection <- projectionOf history
            inspection <-
                expectRight (inspectionExport ExportJson emptyExportScope (historyState history) projection)
            whole <- expectRight (allExport emptyExportScope (historyState history) projection)
            json <- maybe (fail "no json") pure (documentJson inspection)
            field "aggregates" json `shouldBe` (field "aggregates" =<< documentJson whole)
            traverse_
                (\key -> (key, isJust (field key =<< field "aggregates" json)) `shouldBe` (key, True))
                ["asset", "clearing", "reconciliation", "contract", "membership"]
            -- 伏せた欄の欠落も同じく示す
            codes inspection `shouldContain` ["authentication-material"]
        it "shows where each original was last seen, without its sealed locator or custodian" do
            history <- richHistory
            projection <- projectionOf history
            document <-
                expectRight (inspectionExport ExportJson emptyExportScope (historyState history) projection)
            json <- maybe (fail "no json") pure (documentJson document)
            let
                locations = listField "storage" json
            locations `shouldSatisfy` (not . null)
            traverse_
                ( \location -> do
                    traverse_
                        (\key -> (key, isJust (field key location)) `shouldBe` (key, True))
                        [ "location_id"
                        , "evidence_id"
                        , "provider_type"
                        , "availability"
                        , "observed_at"
                        , "last_verified_at"
                        , "verifications"
                        ]
                    texts "locator" location `shouldBe` []
                    texts "custodian" location `shouldBe` []
                )
                locations
            codes document `shouldContain` ["storage-locations"]
        it "renders a text summary and refuses csv and partial filters" do
            sc <- scenario
            history <- richHistory
            projection <- projectionOf history
            document <-
                expectRight
                    (inspectionExport ExportText emptyExportScope (historyState history) projection)
            body <- maybe (fail "no text") pure (documentText document)
            body `shouldSatisfy` T.isInfixOf "税務調査向け出力"
            traverse_
                (\label -> body `shouldSatisfy` T.isInfixOf label)
                ["固定資産：", "消込：", "照合：", "契約：", "原本の保存先：", "構成員："]
            inspectionExport ExportCsv emptyExportScope (scState sc) projection
                `shouldBe` Left (UnsupportedExportFormat ExportCsv)
            case findAllCounterparties (bookCounterparties (scState sc)) of
                [] -> expectationFailure "no counterparty"
                first : _ ->
                    inspectionExport
                        ExportJson
                        emptyExportScope {scopeCounterparty = Just (counterpartyId first)}
                        (scState sc)
                        projection
                        `shouldBe` Left UnsupportedExportScope

    describe "FR-INT-001 hledger 形式の出力" do
        it "writes balanced transactions with dates, account paths and signed JPY amounts" do
            sc <- scenario
            document <- expectRight (hledgerExport emptyExportScope (scState sc))
            documentFormat document `shouldBe` ExportHledgerFormat
            body <- maybe (fail "no text") pure (documentText document)
            let
                ls = T.lines body
                postings = filter (T.isPrefixOf "    ") ls
                amounts =
                    [ read (T.unpack amount) :: Integer
                    | line <- postings
                    , (amount, currency) <- zip (T.words line) (drop 1 (T.words line))
                    , currency == "JPY"
                    ]
            -- 仕訳 2 件・明細 4 行、貸借は符号付きで合計ゼロ
            length postings `shouldBe` 4
            sum amounts `shouldBe` 0
            amounts `shouldSatisfy` all (/= 0)
            ls `shouldSatisfy` any (T.isInfixOf "機材の購入")
            body `shouldSatisfy` T.isInfixOf " JPY"
            body `shouldSatisfy` T.isInfixOf "owl_entry:"
            body `shouldSatisfy` T.isInfixOf "commodity 1000. JPY"
            traverse_ (\code -> codes document `shouldContain` [code]) ["hledger-details", "evidence-originals"]
        it "escapes separators in descriptions and account names instead of breaking the journal" do
            sc <- scenario
            let
                state = scState sc
                chart = bookChart state
                debit = accountId <$> findAccountByCode "1111" chart
                credit = accountId <$> findAccountByCode "2012" chart
                positive = either (const Nothing) Just (mkPositive (Money JPY 7000))
                reason = either (const Nothing) Just (mkReason "記号の確認")
            case (debit, credit, positive, reason) of
                (Just d, Just c, Just amount, Just why) -> do
                    draft <-
                        expectRight
                            ( createDraftEntry
                                (Id (UUID.fromWords 0 0 0 78))
                                DraftInput {
                                    diKind = Regular
                                    , diDate = fromGregorian 2027 3 2
                                    , diDescription = "a;b\nc  d"
                                    , diLines =
                                        [ LineInput d Nothing Debit amount Nothing Nothing Nothing Nothing emptyLineTags
                                        , LineInput c Nothing Credit amount Nothing Nothing Nothing Nothing emptyLineTags
                                        ]
                                    , diOrigin = Manual why
                                    , diPostingKey = Nothing
                                    , diReversal = Nothing
                                    }
                            )
                    let
                        withDraft = applyEvent state (JournalEvent (JournalDrafted draft))
                    document <- expectRight (hledgerExport emptyExportScope withDraft)
                    body <- maybe (fail "no text") pure (documentText document)
                    -- 摘要の ; と改行でコメント化・行分割しない。下書きは ! で示す
                    body `shouldSatisfy` (not . T.isInfixOf "a;b")
                    body `shouldSatisfy` T.isInfixOf "! a"
                    -- どの行も日付行・明細行・コメント行・空行のどれか
                    T.lines body
                        `shouldSatisfy` all
                            ( \line ->
                                T.null line
                                    || T.isPrefixOf ";" line
                                    || T.isPrefixOf "    " line
                                    || T.isPrefixOf "20" line
                                    || T.isPrefixOf "commodity " line
                            )
                _ -> expectationFailure "fixture accounts are missing"
        it
            "keeps the description, the status and the memo as recorded, whatever characters they start with or contain"
            do
                sc <- scenario
                state <-
                    withPosted
                        [
                            ( fromGregorian 2027 3 1
                            , "(株)山田 への売上"
                            , [("1021", Debit, 1000, Just "対象 [2027/99/99] 分, 後半"), ("4001", Credit, 1000, Nothing)]
                            )
                        ,
                            ( fromGregorian 2027 3 2
                            , "!至急 の売上"
                            , [("1021", Debit, 2000, Nothing), ("4001", Credit, 2000, Nothing)]
                            )
                        ]
                        (scState sc)
                document <- expectRight (hledgerExport emptyExportScope state)
                body <- maybe (fail "no text") pure (documentText document)
                results <-
                    runHledger
                        body
                        [ ["check"]
                        , ["descriptions", "--cleared"]
                        , ["descriptions", "--pending"]
                        , ["codes"]
                        , ["tags", "memo", "--values"]
                        , ["tags", "counterparty", "--values"]
                        , ["balance", "-N", "-O", "csv", "資産:流動資産:営業債権及びその他の債権:売掛金"]
                        ]
                case results of
                    [] -> pure ()
                    [_, cleared, pending', transactionCodes, memos, counterparties, balance] -> do
                        cleared `shouldContain` ["(株)山田 への売上"]
                        cleared `shouldContain` ["!至急 の売上"]
                        pending' `shouldBe` []
                        filter (not . T.null) transactionCodes `shouldBe` []
                        memos `shouldBe` ["対象 ［2027/99/99］ 分、 後半"]
                        counterparties `shouldBe` ["機材商事"]
                        balance `shouldSatisfy` any (T.isInfixOf "3000 JPY")
                    _ -> expectationFailure ("unexpected results: " <> show results)
        it "marks posted entries as cleared, and guards a leading parenthesis and brackets" do
            sc <- scenario
            state <-
                withPosted
                    [
                        ( fromGregorian 2027 3 1
                        , "(株)山田"
                        , [("1021", Debit, 1000, Just "[2027/99/99]"), ("4001", Credit, 1000, Nothing)]
                        )
                    ]
                    (scState sc)
            document <- expectRight (hledgerExport emptyExportScope state)
            body <- maybe (fail "no text") pure (documentText document)
            body `shouldSatisfy` T.isInfixOf "2027-03-01 * () (株)山田  ;"
            body `shouldSatisfy` T.isInfixOf "memo:［2027/99/99］"
        it "refuses account and counterparty filters that would unbalance transactions" do
            sc <- scenario
            case findAllCounterparties (bookCounterparties (scState sc)) of
                [] -> expectationFailure "no counterparty"
                first : _ ->
                    hledgerExport
                        emptyExportScope {scopeCounterparty = Just (counterpartyId first)}
                        (scState sc)
                        `shouldBe` Left UnsupportedExportScope

    describe "FR-INT-001 Beancount 形式の出力" do
        it "writes open directives and balanced transactions the real beancount accepts" do
            sc <- scenario
            state <-
                withPosted
                    [
                        ( fromGregorian 2027 3 1
                        , "(株)山田 への売上 \"特記\""
                        , [("1021", Debit, 1000, Just "対象 [2027/99/99] 分, 後半"), ("4001", Credit, 1000, Nothing)]
                        )
                    ,
                        ( fromGregorian 2027 3 2
                        , "!至急 の売上"
                        , [("1021", Debit, 2000, Nothing), ("4001", Credit, 2000, Nothing)]
                        )
                    ]
                    (scState sc)
            document <- expectRight (beancountExport emptyExportScope state)
            documentFormat document `shouldBe` ExportBeancountFormat
            body <- maybe (fail "no text") pure (documentText document)
            body `shouldSatisfy` T.isInfixOf "open Assets:A1021 JPY"
            body `shouldSatisfy` T.isInfixOf "name: \"売掛金\""
            body `shouldSatisfy` T.isInfixOf "2027-03-01 * \"(株)山田 への売上 \\\"特記\\\"\""
            body `shouldSatisfy` T.isInfixOf "memo: \"対象 [2027/99/99] 分, 後半\""
            runBeancount body
        it "refuses account and counterparty filters that would unbalance transactions" do
            sc <- scenario
            case findAllCounterparties (bookCounterparties (scState sc)) of
                [] -> expectationFailure "no counterparty"
                first : _ ->
                    beancountExport
                        emptyExportScope {scopeCounterparty = Just (counterpartyId first)}
                        (scState sc)
                        `shouldBe` Left UnsupportedExportScope

    describe "FR-RUL-007 専門家に見せる資料" do
        it "parses the document codes and rejects unknown ones" do
            map
                parseAdvisorDocument
                [ "blue-return"
                , "income-expense"
                , "consumption-tax"
                , "corporate-statements"
                , "account-breakdown"
                , "business-overview"
                ]
                `shouldBe` map
                    Just
                    [ AdvisorBlueReturn
                    , AdvisorIncomeExpense
                    , AdvisorConsumptionTax
                    , AdvisorCorporateStatements
                    , AdvisorAccountBreakdown
                    , AdvisorBusinessOverview
                    ]
            parseAdvisorDocument "tax-return" `shouldBe` Nothing
            map advisorDocumentCode [minBound .. maxBound]
                `shouldBe` [ "blue-return"
                           , "income-expense"
                           , "consumption-tax"
                           , "corporate-statements"
                           , "account-breakdown"
                           , "business-overview"
                           ]
        it "puts needs-review first and gives every figure its basis and undecided mapping" do
            sc <- scenario
            document <-
                expectRight
                    (advisorExport ExportJson emptyExportScope (Just AdvisorBlueReturn) (scState sc))
            json <- maybe (fail "no json") pure (documentJson document)
            textField "kind" json `shouldBe` Just "advisor"
            -- 先頭の区画が要確認であること（キーの順序で確かめる）
            case json of
                ValueObject pairs ->
                    map fst pairs
                        `shouldSatisfy` \keys ->
                            case (lookup "needs_review" (zip keys [0 :: Int ..]), lookup "figures" (zip keys [0 :: Int ..])) of
                                (Just n, Just f) -> n < f
                                _ -> False
                _ -> expectationFailure "not an object"
            let
                figures = listField "figures" json
            figures `shouldSatisfy` (not . null)
            map (textField "mapping_status") figures
                `shouldBe` replicate (length figures) (Just "undecided")
            map (field "basis") figures `shouldSatisfy` all isJust
            map (textField "net_minor") figures `shouldSatisfy` all isJust
            -- 申告書そのもの・専門家の保証・当局の認定ではないこと
            listField "notices" json
                `shouldContain` [ValueText "not-a-filing-form", ValueText "not-an-expert-guarantee"]
            codes document `shouldContain` ["advisor-field-mapping"]
            isJust (field "sources" json) `shouldBe` True
        it "maps figures to the fields of the blue return form, and leaves the others undecided" do
            state <- withEquity
            (document, figures) <- advisorFiguresOf AdvisorBlueReturn year2027 state
            let
                mapped key =
                    Map.lookup key figures >>= \f -> (,) <$> textField "mapping_status" f <*> textField "form_field" f
            mapped "account:5105" `shouldBe` Just ("mapped", "損益計算書 ⑫ 通信費")
            mapped "account:4001" `shouldBe` Just ("mapped", "損益計算書 ① 売上（収入）金額（雑収入を含む）")
            mapped "account:1021" `shouldBe` Just ("mapped", "貸借対照表 売掛金（期首 G06・期末 G30）")
            -- 様式に同じ名前の欄がない科目は、推測せず未確定のまま
            mapped "account:1012" `shouldBe` Just ("undecided", "")
            codes document `shouldContain` ["advisor-field-mapping"]
        it "does not map figures to the form when the range is not one year the form covers" do
            state <- withEquity
            let
                statuses scope = do
                    (_, figures) <- advisorFiguresOf AdvisorBlueReturn scope state
                    pure (Set.fromList (concatMap (texts "mapping_status") (Map.elems figures)))
            statuses emptyExportScope `shouldReturn` Set.fromList ["undecided"]
            statuses year2027 {scopeFrom = Just (fromGregorian 2026 1 1)}
                `shouldReturn` Set.fromList ["undecided"]
        it
            "FR-RPT-004 balances the balance-sheet figures with the derived profit rows, and shows the opening balances"
            do
                state <- withEquity
                (_, figures) <- advisorFiguresOf AdvisorBlueReturn year2027 state
                let
                    amount key = Map.lookup key figures >>= textField "normal_balance_yen"
                    opening key = Map.lookup key figures >>= textField "opening_yen"
                    total column kind =
                        sum
                            [ read (T.unpack value) :: Integer
                            | f <- Map.elems figures
                            , textField "account_type" f == Just kind
                            , Just value <- [textField column f]
                            ]
                amount "derived:retained-earnings" `shouldBe` Just "300000"
                amount "derived:current-profit" `shouldBe` Just "460000"
                opening "derived:retained-earnings" `shouldBe` Just "300000"
                opening "account:3001" `shouldBe` Just "1000000"
                opening "account:1012" `shouldBe` Just "1300000"
                traverse_
                    (\column -> total column "asset" `shouldBe` total column "liability" + total column "equity")
                    ["normal_balance_yen", "opening_yen"]
                total "normal_balance_yen" "equity" `shouldBe` 1960000
        it "breaks the changes in equity down by account and by entry for a corporation" do
            state <- withEquity
            (_, figures) <- advisorFiguresOf AdvisorCorporateStatements year2027 state
            let
                change key =
                    [ textField column =<< Map.lookup ("equity-change:" <> key) figures
                    | column <- ["opening_yen", "increase_yen", "decrease_yen", "normal_balance_yen"]
                    ]
                details =
                    [ (textField "label" f, textField "increase_yen" f)
                    | (key, f) <- Map.toList figures
                    , "equity-change-detail:" `T.isPrefixOf` key
                    ]
            change "account:3001" `shouldBe` map Just ["1000000", "200000", "0", "1200000"]
            change "derived:retained-earnings" `shouldBe` map Just ["300000", "0", "0", "300000"]
            change "derived:current-profit" `shouldBe` map Just ["0", "460000", "0", "460000"]
            details `shouldBe` [(Just "純資産の変動の内訳：資本金 2027-06-01 増資", Just "200000")]
        it "FR-RUL-007 picks the document from the attributes of the exported period, not the latest one" do
            white <- (\p -> p {profileFiling = WhiteReturn}) <$> individualProfile 2026
            blue <- individualProfile 2027
            let
                state =
                    foldl'
                        applyEvent
                        emptyBookState
                        [ TaxpayerEvent (TaxpayerRegistered (mkId 9) (TaxpayerInput "山田太郎" (Just "山田商店") minBound))
                        , TaxpayerEvent (PeriodProfileRecorded white)
                        , TaxpayerEvent (PeriodProfileRecorded blue)
                        ]
                year y =
                    emptyExportScope {
                        scopeFrom = Just (fromGregorian y 1 1)
                        , scopeTo = Just (fromGregorian y 12 31)
                        }
                chosen scope = do
                    document <- expectRight (advisorExport ExportJson scope Nothing state)
                    pure (documentJson document >>= textField "document")
            chosen (year 2026) `shouldReturn` Just "income-expense"
            chosen (year 2027) `shouldReturn` Just "blue-return"
            chosen emptyExportScope {scopeTo = Just (fromGregorian 2026 6 30)}
                `shouldReturn` Just "income-expense"
            -- 範囲を指定しなければ、最も新しい課税期間
            chosen emptyExportScope `shouldReturn` Just "blue-return"
        it "derives consumption-tax figures from recorded assessments only" do
            history <- richHistory
            document <-
                expectRight
                    ( advisorExport
                        ExportJson
                        emptyExportScope
                        (Just AdvisorConsumptionTax)
                        (historyState history)
                    )
            json <- maybe (fail "no json") pure (documentJson document)
            isJust (field "tax_assessments" json) `shouldBe` True
            textField "document" json `shouldBe` Just "consumption-tax"
        it "renders text and csv, and refuses partial filters" do
            sc <- scenario
            text <-
                expectRight
                    (advisorExport ExportText emptyExportScope Nothing (scState sc))
            body <- maybe (fail "no text") pure (documentText text)
            body `shouldSatisfy` T.isInfixOf "青色申告決算書に対応する資料"
            csv <-
                expectRight (advisorExport ExportCsv emptyExportScope Nothing (scState sc))
            table <- maybe (fail "no table") pure (documentTable csv)
            traverse_
                (\column -> tableColumns table `shouldContain` [column])
                [ "net_minor"
                , "normal_balance_yen"
                , "taxable_base_yen"
                , "tax_amount_yen"
                , "deduction_yen"
                , "needs_review_label"
                , "basis"
                , "derivation"
                , "mapping_status"
                ]
            tableHeaders table
                `shouldSatisfy` \headers ->
                    all
                        (`elem` headers)
                        ["金額（円）", "課税標準額（円）", "消費税額（円）", "控除税額（円）", "要確認", "根拠", "導出方法"]
            case findAllCounterparties (bookCounterparties (scState sc)) of
                [] -> expectationFailure "no counterparty"
                first : _ ->
                    advisorExport
                        ExportJson
                        emptyExportScope {scopeCounterparty = Just (counterpartyId first)}
                        Nothing
                        (scState sc)
                        `shouldBe` Left UnsupportedExportScope

    describe "FR-INS-005 一式に同梱する表" do
        it "balances the balance sheet with the derived profit rows" do
            state <- withEquity
            tables <- expectRight (statementTables year2027 state)
            sheet <- expectJust "balance sheet" (lookup "04_貸借対照表.csv" tables)
            let
                cell column row = lookup column (zip (tableColumns sheet) row)
                total kinds =
                    sum
                        [ read (T.unpack value) :: Integer
                        | row <- tableRows sheet
                        , Just (ValueText kind) <- [cell "account_type_label" row]
                        , kind `elem` (kinds :: [Text])
                        , Just (ValueText value) <- [cell "amount_yen" row]
                        ]
            total ["純資産"] `shouldBe` 1960000
            total ["資産"] `shouldBe` total ["負債", "純資産"]
