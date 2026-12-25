-- | hledger・Beancount 形式の出力（FR-INT-001、設計書 10.4）のテスト。
module Query.Export.PlainTextSpec (spec) where

import Data.Foldable (traverse_)
import Data.Time.Calendar (fromGregorian)
import Test.Hspec

import Data.Text qualified as T
import Data.UUID.Types qualified as UUID

import Domain.Book (applyEvent, bookChart, bookCounterparties)
import Domain.Book.Account (Side (..), accountId, findAccountByCode)
import Domain.Event (DomainEvent (..))
import Domain.Ledger.Journal
    ( DraftInput (..)
    , EntryKind (..)
    , JournalEvent (..)
    , LineInput (..)
    , Origin (..)
    , createDraftEntry
    )
import Domain.Management.Tags (emptyLineTags)
import Domain.Master.Counterparty (counterpartyId, findAllCounterparties)
import Domain.Shared.Id (Id (..))
import Domain.Shared.Money (Currency (JPY), Money (..), mkPositive)
import Domain.Shared.Reason (mkReason)
import Query.Export
import Query.Export.Fixture
import Support.AppFixtures (Scenario (..), scenario)
import Support.Platform (runBeancount, runHledger)


spec :: Spec
spec = do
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
