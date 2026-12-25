-- | 追跡と書き出しのコマンド（設計書 11.2）のテスト。
module Interface.Cli.InquirySpec (spec) where

import Data.Time.Calendar (fromGregorian)
import Test.Hspec

import Interface.Cli
import Query.Export (ExportFormat (..))
import Query.Traceability (Direction (..))


spec :: Spec
spec = describe "parseLaunch" $ do
    describe "owl trace / graph / explain（設計書 6.13・11.2）" $ do
        it "FR-TRC-011 parses trace with direction and book" $ do
            parseInvocation ["trace", "JE-12345678"]
                `shouldBe` Right (ExplainBook "." (TraceAction "JE-12345678" Both))
            parseInvocation ["trace", "JE-12345678/2", "--up", "--book", "books"]
                `shouldBe` Right (ExplainBook "books" (TraceAction "JE-12345678/2" Upstream))
            parseInvocation ["trace", "EVD-12345678", "--down"]
                `shouldBe` Right (ExplainBook "." (TraceAction "EVD-12345678" Downstream))
        it "FR-GRP-008 FR-GRP-010 parses graph depth, limit, direction and as-of" $ do
            parseInvocation ["graph", "JE-12345678/2"]
                `shouldBe` Right (ExplainBook "." (GraphAction "JE-12345678/2" 10 50 Both AsOfCurrent noFilter))
            parseInvocation
                ["graph", "JE-12345678", "--depth", "3", "--limit", "5", "--as-of", "2027-02-28"]
                `shouldBe` Right
                    ( ExplainBook
                        "."
                        (GraphAction "JE-12345678" 3 5 Both (AsOfDayInput (fromGregorian 2027 2 28)) noFilter)
                    )
            parseInvocation ["graph", "JE-12345678", "--at", "TX-12345678"]
                `shouldBe` Right
                    (ExplainBook "." (GraphAction "JE-12345678" 10 50 Both (AsOfTxInput "TX-12345678") noFilter))
        it "FR-TRC-013 parses explain for a record, a balance and a figure" $ do
            parseInvocation ["explain", "DEC-12345678"]
                `shouldBe` Right (ExplainBook "." (ExplainAction (ExplainEntity "DEC-12345678")))
            parseInvocation ["explain", "balance", "2012", "--as-of", "2027-12-31"]
                `shouldBe` Right
                    ( ExplainBook
                        "."
                        (ExplainAction (ExplainBalance "2012" (Just (fromGregorian 2027 12 31))))
                    )
            parseInvocation ["explain", "figure", "RPT-12345678", "account:2012"]
                `shouldBe` Right
                    (ExplainBook "." (ExplainAction (ExplainFigure "RPT-12345678" "account:2012")))
        it "refuses malformed trace, graph and explain arguments" $
            map
                parseInvocation
                [ ["trace"]
                , ["trace", "a", "b"]
                , ["trace", "a", "--up", "--down"]
                , ["trace", "a", "--bogus"]
                , ["graph"]
                , ["graph", "a", "--depth", "deep"]
                , ["graph", "a", "--as-of", "2027-02-28", "--at", "TX-12345678"]
                , ["graph", "a", "--as-of", "not-a-date"]
                , ["explain"]
                , ["explain", "balance"]
                , ["explain", "figure", "RPT-12345678"]
                , ["explain", "a", "b", "c"]
                ]
                `shouldSatisfy` all \case
                    Left (CommandUsage _) -> True
                    _ -> False

    describe "owl export（設計書 10.4）" $ do
        it "FR-EXP-002 parses journal with CSV by default and filters in any order" $ do
            parseInvocation ["export", "journal"]
                `shouldBe` Right
                    ( ExportBook
                        "."
                        (ExportAction ExportJournal Nothing ExportCsv Nothing Nothing Nothing Nothing Nothing Nothing Nothing)
                    )
            parseInvocation
                [ "export"
                , "journal"
                , "--counterparty"
                , "CP-12345678"
                , "--out"
                , "journal.json"
                , "--format"
                , "json"
                , "--from"
                , "2027-02-01"
                , "--to"
                , "2027-02-28"
                , "--account"
                , "2012"
                , "--book"
                , "books"
                ]
                `shouldBe` Right
                    ( ExportBook
                        "books"
                        ( ExportAction
                            ExportJournal
                            Nothing
                            ExportJson
                            (Just "journal.json")
                            Nothing
                            (Just (fromGregorian 2027 2 1))
                            (Just (fromGregorian 2027 2 28))
                            Nothing
                            (Just "2012")
                            (Just "CP-12345678")
                        )
                    )
        it "FR-EXP-003 FR-EXP-004 FR-EXP-001 parses report, trace and all with their formats" $ do
            parseInvocation ["export", "report", "RPT-12345678", "--format", "text", "--period", "2027-03"]
                `shouldBe` Right
                    ( ExportBook
                        "."
                        ( ExportAction
                            ExportReport
                            (Just "RPT-12345678")
                            ExportText
                            Nothing
                            (Just "2027-03")
                            Nothing
                            Nothing
                            Nothing
                            Nothing
                            Nothing
                        )
                    )
            parseInvocation ["export", "trace", "JE-12345678", "--at", "TX-12345678"]
                `shouldBe` Right
                    ( ExportBook
                        "."
                        ( ExportAction
                            ExportTrace
                            (Just "JE-12345678")
                            ExportJson
                            Nothing
                            Nothing
                            Nothing
                            Nothing
                            (Just "TX-12345678")
                            Nothing
                            Nothing
                        )
                    )
            parseInvocation ["export", "all", "--out", "all.json"]
                `shouldBe` Right
                    ( ExportBook
                        "."
                        ( ExportAction
                            ExportAll
                            Nothing
                            ExportJson
                            (Just "all.json")
                            Nothing
                            Nothing
                            Nothing
                            Nothing
                            Nothing
                            Nothing
                        )
                    )
        it "FR-EXP-005 refuses conflicting, inverted and inapplicable options" $
            map
                parseInvocation
                [ ["export"]
                , ["export", "bogus"]
                , ["export", "journal", "JE-12345678"]
                , ["export", "all", "JE-12345678"]
                , ["export", "trace", "--format", "csv"]
                , ["export", "all", "--format", "text"]
                , ["export", "journal", "--format", "text"]
                , ["export", "journal", "--format", "xml"]
                , ["export", "journal", "--period", "2027-02", "--from", "2027-02-01"]
                , ["export", "journal", "--from", "2027-02-28", "--to", "2027-02-01"]
                , ["export", "journal", "--period", "2027-13"]
                , ["export", "journal", "--period", "2027-2"]
                , ["export", "report", "--counterparty", "CP-12345678"]
                , ["export", "trace", "--account", "2012"]
                , ["export", "journal", "--out"]
                , ["export", "journal", "--out", "a", "--out", "b"]
                , ["export", "journal", "--bogus", "x"]
                , ["export", "journal", "--from", "not-a-date"]
                ]
                `shouldBe` replicate 18 (Left (CommandUsage Export))
        it "FR-INS-005 FR-INT-001 FR-RUL-007 parses inspection, hledger and advisor exports" $ do
            parseInvocation ["export", "inspection"]
                `shouldBe` Right
                    ( ExportBook
                        "."
                        ( ExportAction
                            ExportInspection
                            Nothing
                            ExportJson
                            Nothing
                            Nothing
                            Nothing
                            Nothing
                            Nothing
                            Nothing
                            Nothing
                        )
                    )
            parseInvocation ["export", "hledger", "--format", "hledger", "--out", "books.journal"]
                `shouldBe` Right
                    ( ExportBook
                        "."
                        ( ExportAction
                            ExportHledger
                            Nothing
                            ExportHledgerFormat
                            (Just "books.journal")
                            Nothing
                            Nothing
                            Nothing
                            Nothing
                            Nothing
                            Nothing
                        )
                    )
            parseInvocation ["export", "advisor", "blue-return", "--format", "text"]
                `shouldBe` Right
                    ( ExportBook
                        "."
                        ( ExportAction
                            ExportAdvisor
                            (Just "blue-return")
                            ExportText
                            Nothing
                            Nothing
                            Nothing
                            Nothing
                            Nothing
                            Nothing
                            Nothing
                        )
                    )
            map
                parseInvocation
                [ ["export", "inspection", "--format", "csv"]
                , ["export", "inspection", "--account", "2012"]
                , ["export", "hledger", "--format", "json"]
                , ["export", "hledger", "--counterparty", "CP-12345678"]
                , ["export", "advisor", "bogus"]
                , ["export", "advisor", "blue-return", "--account", "2012"]
                ]
                `shouldBe` replicate 6 (Left (CommandUsage Export))
