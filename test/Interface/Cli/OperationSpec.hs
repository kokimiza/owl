-- | 記録の操作のコマンド（設計書 11.2）のテスト。
module Interface.Cli.OperationSpec (spec) where

import Data.Time.Calendar (fromGregorian)
import Test.Hspec

import Data.Set qualified as Set
import Data.Text qualified as T

import Application.Port.Clearing.RecordClearing (AllocationRequest (..), ClearingRequest (..))
import Application.Port.Closing.ClosePeriod (ClosePeriodRequest (..))
import Application.Port.Decision.RecordDecision (RecordDecisionRequest (..))
import Application.Port.Ingestion.DefineImportProfile (DefineImportProfileRequest (..))
import Application.Port.Journal.CreateDraftJournal (CreateDraftJournalRequest (..))
import Application.Port.Journal.ReverseJournal (ReverseJournalRequest (..))
import Application.Port.Resolve.Input
    ( AckRequest (..)
    , DecisionRequest (..)
    , JournalRequest (..)
    , LineRequest (..)
    , PeriodEffectRequest (..)
    )
import Application.Port.Tax.ConfirmLineTax (ConfirmLineTaxRequest (..), RegistrationRequest (..))
import Application.Port.Tax.RecordTaxReturn (AmendsRequest (..), RecordTaxReturnRequest (..))
import Application.Port.Tax.WithdrawTaxReturn (WithdrawTaxReturnRequest (..))
import Domain.Book (emptyCheckInputs)
import Domain.Book.Account (Side (..))
import Domain.Ingestion
    ( AmountColumns (..)
    , AmountFormat (..)
    , Column (..)
    , DateFormat (..)
    , Encoding (..)
    , NegativeFormat (..)
    , ProfileInput (..)
    )
import Domain.Ledger.JournalEntry (EntryKind (..))
import Domain.Management.Tags (TaxTreatment (StandardRated))
import Domain.Shared.DateRange (mkDateRange)
import Domain.TaxReturn (FiledTax (IncomeTax))
import Interface.Catalog.Language (Language (..))
import Interface.Catalog.Launch (usageText)
import Interface.Cli
import Interface.Cli.Operation
import Query.Traceability (Direction (..), NodeKind (..), RelationKind (..))


spec :: Spec
spec = describe "parseLaunch" $ do
    describe "11.2 記録の操作のコマンド" $ do
        it "FR-CLS-010 parses owl close with acknowledgements, and refuses a malformed acknowledgement" $ do
            parseInvocation ["close", "2027-01", "--ack", "CHK-EVD-04=別途保管"]
                `shouldBe` Right
                    ( Operate
                        "."
                        ( OnPeriod
                            (ClosePeriodOp (ClosePeriodRequest "2027-01" [AckRequest "CHK-EVD-04" "別途保管"] emptyCheckInputs))
                        )
                    )
            map
                parseInvocation
                [["close", "2027-01", "--ack", "CHK-EVD-04"], ["close"], ["close", "2027-01", "2027-02"]]
                `shouldBe` replicate 3 (Left (CommandUsage Close))
        it "FR-AMD-004 reads a filed return, an amendment and a withdrawal, and refuses half an amendment" $ do
            let
                filing words' = parseInvocation (["tax", "return"] <> words')
                first' = ["TP2027", "--of", "income", "--on", "2028-03-10"]
                request = RecordTaxReturnRequest "TP2027" IncomeTax (read "2028-03-10")
                record r = Right (Operate "." (OnTax (RecordTaxReturnOp r)))
            filing (first' <> ["--report", "RPT-1"]) `shouldBe` record (request (Just "RPT-1") Nothing)
            filing (first' <> ["--amends", "RTN-1", "--by-authority", "--reason", "r"])
                `shouldBe` record (request Nothing (Just (AmendsRequest "RTN-1" True "r")))
            filing ["withdraw", "RTN-1", "--reason", "r"]
                `shouldBe` Right (Operate "." (OnTax (WithdrawTaxReturnOp (WithdrawTaxReturnRequest "RTN-1" "r"))))
            map
                filing
                [ first' <> ["--amends", "RTN-1"]
                , first' <> ["--reason", "r"]
                , first' <> ["--by-authority"]
                , ["TP2027", "--of", "所得税", "--on", "2028-03-10"]
                , ["TP2027", "--of", "income"]
                , ["withdraw", "RTN-1"]
                , ["withdraw", "RTN-1", "--reason", "r", "--of", "income"]
                ]
                `shouldBe` replicate 7 (Left (CommandUsage TaxCommand))
        it "FR-JNL-015 reads the items of a line's tax confirmed later, and refuses a check without its day" $ do
            let
                confirm words' = parseInvocation (["tax", "confirm", "JE-1/1"] <> words' <> ["--reason", "r"])
                request = ConfirmLineTaxRequest "JE-1/1"
                confirmed r = Right (Operate "." (OnTax (ConfirmLineTaxOp r)))
                day = read "2027-03-01"
            confirm ["--treatment", "standard-rated", "--rate", "10", "--price", "unconfirmed", "--tax", "100"]
                `shouldBe` confirmed (request (Just StandardRated) (Just (1 / 10)) (Just Nothing) (Just 100) Nothing "r")
            confirm ["--registration", "T1", "--checked-on", "2027-03-01"]
                `shouldBe` confirmed (request Nothing Nothing Nothing Nothing (Just (NumberRequest "T1" (Just day))) "r")
            confirm ["--not-registered", "--checked-on", "2027-03-01"]
                `shouldBe` confirmed (request Nothing Nothing Nothing Nothing (Just (NotRegisteredRequest day)) "r")
            map
                confirm
                [ []
                , ["--not-registered"]
                , ["--checked-on", "2027-03-01"]
                , ["--registration", "T1", "--not-registered", "--checked-on", "2027-03-01"]
                , ["--treatment", "taxable"]
                ]
                `shouldBe` replicate 5 (Left (CommandUsage TaxCommand))
        it "FR-JNL-007 reads lines with and without a sub-account, a counterparty and a due date" $
            parseInvocation
                [ "journal"
                , "new"
                , "--date"
                , "2027-03-01"
                , "--desc"
                , "d"
                , "--line"
                , "1111:dr:500"
                , "--line"
                , "2012:SUB-1:cr:500:CP-1:2027-03-31"
                , "--reason"
                , "r"
                ]
                `shouldBe` Right
                    ( Operate
                        "."
                        ( OnJournal
                            ( CreateDraftJournalOp
                                ( CreateDraftJournalRequest
                                    Regular
                                    (fromGregorian 2027 3 1)
                                    "d"
                                    [ LineRequest "1111" Debit 500 Nothing Nothing Nothing Nothing Nothing []
                                    , LineRequest
                                        "2012"
                                        Credit
                                        500
                                        (Just "CP-1")
                                        (Just (fromGregorian 2027 3 31))
                                        Nothing
                                        Nothing
                                        (Just "SUB-1")
                                        []
                                    ]
                                    "r"
                                    Nothing
                                )
                            )
                        )
                    )
        it "FR-JNL-007 refuses a line without a side, an amount that is not a number and a blank reason" $
            map
                parseInvocation
                [ ["journal", "new", "--date", "2027-03-01", "--desc", "d", "--line", "1111:500", "--reason", "r"]
                , ["journal", "new", "--date", "2027-03-01", "--desc", "d", "--line", "1111:dr:five", "--reason", "r"]
                , ["journal", "new", "--date", "2027-03-01", "--desc", "d", "--line", "1111:dr:5", "--reason", " "]
                ]
                `shouldBe` replicate 3 (Left (CommandUsage Journal))
        it "FR-COR-001 parses owl reverse with --cascade" $
            parseInvocation
                ["reverse", "JE-1", "--date", "2027-03-02", "--reason", "誤り", "--cascade", "--book", "b"]
                `shouldBe` Right
                    ( Operate
                        "b"
                        (OnJournal (ReverseJournalOp (ReverseJournalRequest "JE-1" (fromGregorian 2027 3 2) "誤り" True)))
                    )
        it "FR-CLR-001 parses allocations of owl clear and refuses one without an amount" $ do
            parseInvocation ["clear", "2012", "--date", "2027-03-31", "--to", "JE-1/2:JE-2/1=600"]
                `shouldBe` Right
                    ( Operate
                        "."
                        ( OnSettlement
                            ( RecordClearingOp
                                (ClearingRequest "2012" (fromGregorian 2027 3 31) [AllocationRequest "JE-1/2" "JE-2/1" 600] Nothing)
                            )
                        )
                    )
            map
                parseInvocation
                [ ["clear", "2012", "--date", "2027-03-31", "--to", "JE-1/2:JE-2/1"]
                , ["clear", "2012", "--date", "2027-03-31"]
                ]
                `shouldBe` replicate 2 (Left (CommandUsage Clear))
        it "11.1 refuses an unknown option and an option given twice" $
            map
                parseInvocation
                [ ["post", "JE-1", "--bogus", "x"]
                , ["reverse", "JE-1", "--date", "2027-03-02", "--date", "2027-03-03", "--reason", "r"]
                ]
                `shouldBe` [Left (CommandUsage Post), Left (CommandUsage Reverse)]
        it "11.2 owl amend reads the rest as the operation of the record's kind" $ do
            let
                same amend other = parseInvocation amend `shouldBe` parseInvocation other
                decision =
                    [ "--kind"
                    , "measurement"
                    , "--treatment"
                    , "費用計上"
                    , "--date"
                    , "2027-02-10"
                    , "--line"
                    , "5110:dr:10"
                    , "--line"
                    , "1012:cr:10"
                    , "--desc"
                    , "訂正"
                    ]
            same
                (["amend", "DEC-1", "EVT-1"] <> decision <> ["--because", "r"])
                (["decide", "supersede", "DEC-1", "EVT-1"] <> decision <> ["--because", "r"])
            same
                (["amend", "JE-1", "--method", "adjust"] <> decision)
                (["decide", "new", "JE-1", "--adjust", "JE-1"] <> decision)
            same
                ["amend", "CLR-1", "2012", "--date", "2027-03-31", "--to", "JE-1/2:JE-2/1=5", "--reason", "r"]
                [ "clear"
                , "correct"
                , "CLR-1"
                , "2012"
                , "--date"
                , "2027-03-31"
                , "--to"
                , "JE-1/2:JE-2/1=5"
                , "--reason"
                , "r"
                ]
            -- 方式のない仕訳の訂正・種別の分からない識別子は使い方を示す
            map
                parseInvocation
                [["amend", "JE-1"] <> decision, ["amend", "3f9a2c71", "--reason", "r"], ["amend"]]
                `shouldBe` replicate 3 (Left (CommandUsage Amend))
        it "6.17.8 owl decide reads the effects per year and the year it cannot be estimated before" $ do
            let
                base =
                    [ "decide"
                    , "new"
                    , "EVT-1"
                    , "--kind"
                    , "measurement"
                    , "--treatment"
                    , "費用計上"
                    , "--date"
                    , "2027-02-10"
                    , "--no-posting"
                    ]
                effects = \case
                    Right (Operate _ (OnDecision (RecordDecisionOp (RecordDecisionRequest d _)))) ->
                        Just (drPeriodEffects d, drImpracticable d, drBasisFacts d)
                    _ -> Nothing
            effects
                ( parseInvocation
                    ( base
                        <> ["--effect", "FY2026:5111:-300", "--effect", "FY2025:3011:300"]
                        <> ["--impracticable", "FY2025=資料がない", "--basis", "根拠=a=b"]
                    )
                )
                `shouldBe` Just
                    ( [PeriodEffectRequest "FY2026" "5111" (-300), PeriodEffectRequest "FY2025" "3011" 300]
                    , Just ("FY2025", "資料がない")
                    , [("根拠", "a=b")]
                    )
            map
                (parseInvocation . (base <>))
                [["--effect", "FY2026:5111"], ["--effect", "FY2026:5111:x"], ["--basis", "根拠"], ["--basis", "=x"]]
                `shouldBe` replicate 4 (Left (CommandUsage Decide))
        it
            "D3 leaves a decision whose postings and journal description disagree to the domain, which names the reason"
            $ do
                let
                    decided options =
                        parseInvocation
                            ( ["decide", "new", "EVT-1", "--kind", "measurement", "--treatment", "費用計上"]
                                <> ["--date", "2027-02-10"]
                                <> options
                            )
                    journalOf = \case
                        Right (Operate _ (OnDecision (RecordDecisionOp (RecordDecisionRequest _ journal)))) -> Just journal
                        _ -> Nothing
                journalOf (decided ["--line", "5110:dr:10", "--line", "1012:cr:10"]) `shouldBe` Just Nothing
                (jrDescription <$>) <$> journalOf (decided ["--no-posting", "--desc", "摘要"])
                    `shouldBe` Just (Just "摘要")
        it "11.2 owl post takes either an entry or --all-valid, and a period only with --all-valid" $
            map
                parseInvocation
                [ ["post", "JE-1", "--all-valid"]
                , ["post"]
                , ["post", "--all-valid", "--ack-duplicate", "JE-1"]
                , ["post", "JE-1", "--period", "2027-03"]
                ]
                `shouldBe` [ Left (CommandUsage Post)
                           , Left (CommandUsage Post)
                           , Left (CommandUsage Post)
                           , Left (UnusedOption "--period")
                           ]
        it "UX-002 the usage names every command for recording" $
            [ c
            | c <-
                [ "close"
                , "period"
                , "asset"
                , "report"
                , "clear"
                , "reconcile"
                , "taxpayer"
                , "event"
                , "match"
                , "journal"
                , "opening"
                , "post"
                , "reverse"
                , "decide"
                , "assess"
                , "add"
                , "import"
                , "account"
                , "master"
                , "amend"
                ]
            , not (T.isInfixOf ("owl " <> c <> " ") (usageText English))
            ]
                `shouldBe` []
        it
            "FR-GRP-005 parses the relation, kind and period filters of owl graph, and refuses an unknown name"
            $ do
                parseInvocation
                    [ "graph"
                    , "JE-1"
                    , "--relations"
                    , "evidenced-by,clears"
                    , "--kinds"
                    , "journal,evidence"
                    , "--period"
                    , "2027-02"
                    ]
                    `shouldBe` Right
                        ( ExplainBook
                            "."
                            ( GraphAction
                                "JE-1"
                                10
                                50
                                Both
                                AsOfCurrent
                                ( GraphFilter
                                    (Just (Set.fromList [EvidencedBy, Clears]))
                                    (Just (Set.fromList [JournalNode, EvidenceNode]))
                                    (mkDateRange (fromGregorian 2027 2 1) (fromGregorian 2027 2 28))
                                )
                            )
                        )
                map
                    parseInvocation
                    [ ["graph", "JE-1", "--relations", "bogus"]
                    , ["graph", "JE-1", "--kinds", "journal,"]
                    , ["graph", "JE-1", "--period", "2027-13"]
                    ]
                    `shouldBe` replicate 3 (Left (CommandUsage Graph))
        it "FR-IMP-001 FR-IMP-002 parses owl import of a statement file and the definition of a profile" $ do
            parseInvocation
                [ "import"
                , "bank.csv"
                , "--profile"
                , "bank"
                , "--account"
                , "1012"
                , "--from"
                , "2027-02-01"
                , "--to"
                , "2027-02-28"
                ]
                `shouldBe` Right
                    ( Operate
                        "."
                        (ImportStatementOp "bank.csv" "bank" "1012" (Just (fromGregorian 2027 2 1, fromGregorian 2027 2 28)))
                    )
            parseInvocation
                [ "import"
                , "profile"
                , "bank"
                , "--date"
                , "日付"
                , "--amount"
                , "4"
                , "--description"
                , "摘要"
                , "--balance"
                , "残高"
                , "--encoding"
                , "cp932"
                ]
                `shouldBe` Right
                    ( Operate
                        "."
                        ( OnIngestion
                            ( DefineImportProfileOp
                                ( DefineImportProfileRequest
                                    "bank"
                                    ProfileInput {
                                        profileEncoding = Cp932
                                        , profileDelimiter = ','
                                        , profileHeaderRows = 1
                                        , profileDate = (Named "日付", YmdSlash)
                                        , profileAmount = Signed (Numbered 4)
                                        , profileAmountFormat = AmountFormat True Minus
                                        , profileDescription = [Named "摘要"]
                                        , profileCounterparty = Nothing
                                        , profileReference = Nothing
                                        , profileBalance = Just (Named "残高")
                                        }
                                )
                            )
                        )
                    )
            -- 口座・プロファイルの欠落、期間の片側だけ、金額の列の両方の指定、摘要の列の欠落は使い方を示す
            map
                parseInvocation
                [ ["import", "bank.csv", "--profile", "bank"]
                , ["import", "bank.csv", "--profile", "bank", "--account", "1012", "--from", "2027-02-01"]
                ,
                    [ "import"
                    , "profile"
                    , "bank"
                    , "--date"
                    , "1"
                    , "--amount"
                    , "2"
                    , "--in"
                    , "3"
                    , "--out"
                    , "4"
                    , "--description"
                    , "5"
                    ]
                , ["import", "profile", "bank", "--date", "1", "--amount", "2"]
                ]
                `shouldBe` replicate 4 (Left (CommandUsage Import))
        it "UX-014 owl show shows any record by its ID through the explanation of the record" $ do
            parseInvocation ["show", "JE-1", "--book", "b"]
                `shouldBe` Right (ExplainBook "b" (ExplainAction (ExplainEntity "JE-1")))
            map parseInvocation [["show"], ["show", "balance", "PPE"], ["show", "JE-1", "JE-2"]]
                `shouldBe` replicate 3 (Left (CommandUsage ShowCommand))
