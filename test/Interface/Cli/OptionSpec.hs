-- | 起動の引数：全体の形・使わない選択肢・主体の指定（設計書 11.2）のテスト。
module Interface.Cli.OptionSpec (spec) where

import Data.Time.Calendar (fromGregorian)
import Test.Hspec

import Data.Text qualified as T

import Interface.Catalog.Language (Language (..))
import Interface.Catalog.Launch (launchErrorText, usageText)
import Interface.Cli
import Query.Traceability (Direction (..))


spec :: Spec
spec = describe "parseLaunch" $ do
    it "UX-019 names an unknown command and shows usage in Japanese" $ do
        launchErrorText Japanese (UnknownCommand "unknowncmd")
            `shouldSatisfy` T.isInfixOf "unknowncmd"
        usageText Japanese `shouldSatisfy` T.isInfixOf "owl export inspection [--format json|text]"

    it "DR-042 labels experimental forms in help and error messages" $ do
        let
            forms lang prefix = filter (T.isInfixOf prefix) (T.lines (usageText lang))
            marked = T.isSuffixOf "[試験的]"
        forms Japanese "owl sandbox new" `shouldSatisfy` any marked
        forms Japanese "owl tax return PERIOD" `shouldSatisfy` (\xs -> map marked xs == [False, True])
        launchErrorText English (CommandUsage Explore) `shouldSatisfy` T.isInfixOf "[Experimental]"

    it "FR-EYR-132 distinguishes listing and choosing a recovery from using a code" $ do
        parseInvocation ["peer", "recover", "--choices"] `shouldBe` Right (RecoveryChoices "." Nothing)
        parseInvocation ["peer", "recover", "--choose", "id"]
            `shouldBe` Right (RecoveryChoices "." (Just "id"))
        parseInvocation ["peer", "recover", "--choose"] `shouldBe` Left (CommandUsage Recover)
    describe "UX-001 UX-012 options the command does not use" do
        it "refuses an option the command accepts elsewhere but ignores here, instead of dropping it" do
            parseInvocation ["trace", "JE-12345678", "--depth", "3"] `shouldBe` Left (UnusedOption "--depth")
            parseInvocation ["trace", "JE-12345678", "--period", "2026"]
                `shouldBe` Left (UnusedOption "--period")
            parseInvocation ["explain", "DEC-12345678", "--limit", "5"] `shouldBe` Left (UnusedOption "--limit")
        it "keeps every option the command uses, even when its value equals the default" do
            parseInvocation ["graph", "JE-12345678", "--depth", "10", "--limit", "50", "--book", "."]
                `shouldBe` Right (ExplainBook "." (GraphAction "JE-12345678" 10 50 Both AsOfCurrent noFilter))
            parseInvocation ["trace", "JE-12345678", "--up", "--book", "books"]
                `shouldBe` Right (ExplainBook "books" (TraceAction "JE-12345678" Upstream))
        it "refuses a flag the command ignores even when a positional argument follows it" do
            parseInvocation ["explain", "--up", "DEC-12345678"] `shouldBe` Left (UnusedOption "--up")
            -- 使われているフラグの後の位置引数は、そのまま読む
            parseInvocation ["trace", "--up", "JE-12345678"]
                `shouldBe` Right (ExplainBook "." (TraceAction "JE-12345678" Upstream))
        it "names an option given twice when only one of them would be used" do
            parseInvocation
                ["reverse", "JE-12345678", "--date", "2026-01-31", "--reason", "r", "--cascade", "--cascade"]
                `shouldBe` Left (DuplicateOption "--cascade")
            -- 一度なら使われている（重複の判定が空虚でない）
            parseInvocation ["reverse", "JE-12345678", "--date", "2026-01-31", "--reason", "r", "--cascade"]
                `shouldSatisfy` either (const False) (const True)
            launchErrorText Japanese (DuplicateOption "--cascade") `shouldSatisfy` T.isInfixOf "--cascade"
            launchErrorText English (DuplicateOption "--cascade") `shouldSatisfy` T.isInfixOf "--cascade"
        it "keeps an option repeated on purpose" do
            parseInvocation
                [ "journal"
                , "new"
                , "--date"
                , "2026-01-01"
                , "--desc"
                , "x"
                , "--line"
                , "1000:dr:100"
                , "--line"
                , "4000:cr:100"
                , "--reason"
                , "r"
                ]
                `shouldSatisfy` either (const False) (const True)
        it "names the unused option in the message" do
            launchErrorText Japanese (UnusedOption "--depth") `shouldSatisfy` T.isInfixOf "--depth"
            launchErrorText English (UnusedOption "--depth") `shouldSatisfy` T.isInfixOf "--depth"
    it "AC-079 rejects inverted export ranges before opening a book" do
        parseInvocation
            ["compliance", "export", "--from", "2026-02-01", "--to", "2026-01-01", "--out", "new"]
            `shouldBe` Left (CommandUsage Compliance)
    it "AC-078 refuses conflicting amounts instead of dropping one" do
        parseInvocation ["evidence", "search", "--amount", "10", "--min", "2"]
            `shouldBe` Left (CommandUsage Evidence)
    it "ST2 refuses unsupported provider kinds" do
        parseInvocation ["storage", "add", "s3", "example"] `shouldBe` Left (CommandUsage Storage)
    it "ST4 parses a scoped verification" do
        parseInvocation ["storage", "verify", "--disk", "disk", "--evidence", "EVD-123456"]
            `shouldBe` Right (Originals "." (Just "disk") (VerifyElectronic (Just "EVD-123456") Nothing))
    it "FR-CTR-004 parses contract list and evidence linking" do
        parseInvocation ["contract", "list"] `shouldBe` Right (Contracts "." ListContractsAction)
        parseInvocation ["contract", "link-evidence", "CTR-1", "EVD-1", "--reason", "契約書"]
            `shouldBe` Right
                (Contracts "." (LinkContractEvidenceAction "CTR-1" "EVD-1" "契約書"))
        parseInvocation ["contract", "add", "--title", "賃貸借"]
            `shouldBe` Left (CommandUsage Contract)
    it "UX-012 never takes an option name for the value of another option" do
        -- 値を書き忘れたとき、次のオプションを帳簿のフォルダや識別子として読まない
        parseInvocation ["unlock", "--book", "--force", "b"] `shouldBe` Left (CommandUsage Unlock)
        parseInvocation ["sync", "quarantine", "--discard", "--force", "abc"]
            `shouldBe` Left (CommandUsage Sync)
        parseInvocation ["doctor", "--book", "--x"] `shouldBe` Left (CommandUsage Doctor)
        parseInvocation ["unlock", "--force", "--book", "b"] `shouldBe` Right (UnlockBook "b")
    it "UX-012 names an option given twice, flags included" do
        parseInvocation ["trace", "--up", "--up", "JE-1"] `shouldBe` Left (DuplicateOption "--up")
        parseInvocation ["unlock", "--force", "--force"] `shouldBe` Left (DuplicateOption "--force")
    it "FR-DLN-005 parses deadlines list, completion and rule adoption" do
        parseInvocation ["deadlines", "--all"]
            `shouldBe` Right (Deadlines "." (ListDeadlinesAction Nothing Nothing True))
        parseInvocation ["deadlines", "complete", "income-tax.filing@TP2026", "--on", "2027-03-01"]
            `shouldBe` Right
                ( Deadlines
                    "."
                    (CompleteDeadlineAction "income-tax.filing@TP2026" (Just (fromGregorian 2027 3 1)) Nothing)
                )
        parseInvocation ["deadlines", "adopt-rules"]
            `shouldBe` Right (Deadlines "." (AdoptRulesAction Nothing))
        parseInvocation ["deadlines", "reopen", "x"]
            `shouldBe` Left (CommandUsage DeadlinesCommand)
    it "9.8.5 treats an incomplete init as a command usage error" $
        parseInvocation ["init"] `shouldSatisfy` \case
            Left (CommandUsage _) -> True
            _ -> False
    it "9.16 rejects unsupported migration targets before opening a book" $
        parseInvocation ["migrate", "--to", "3"] `shouldSatisfy` \case
            Left (CommandUsage _) -> True
            _ -> False
    it "9.8.4 parses peer rotate-keys with an optional book folder" $ do
        parseInvocation ["peer", "rotate-keys"] `shouldBe` Right (RotateKeysBook ".")
        parseInvocation ["peer", "rotate-keys", "--book", "books"] `shouldBe` Right (RotateKeysBook "books")
        parseInvocation ["peer", "rotate-keys", "books"] `shouldSatisfy` \case
            Left (CommandUsage _) -> True
            _ -> False
    it "opens the working folder and starts hushway by default" $
        parseLaunch [] `shouldBe` Right (Launch "." (NetworkLive "0.0.0.0:4433" []))
    it "takes the book folder, where to listen and whom to dial" $
        parseLaunch
            [ "--listen"
            , "127.0.0.1:5000"
            , "books"
            , "--dial"
            , "192.168.1.20:4433"
            , "--dial"
            , "192.168.1.21:4433"
            ]
            `shouldBe` Right (Launch "books" (NetworkLive "127.0.0.1:5000" ["192.168.1.20:4433", "192.168.1.21:4433"]))
    it "NFR-REL-005 can run without the network, or with a feed marked as a demonstration" $ do
        parseLaunch ["--offline"] `shouldBe` Right (Launch "." NetworkOff)
        parseLaunch ["--network-demo", "books"] `shouldBe` Right (Launch "books" NetworkDemo)
    it "refuses what it does not understand instead of guessing" $
        map
            (\args -> (args, parseLaunch args))
            [ ["--bogus"]
            , ["--dial"]
            , ["--listen"]
            , ["a", "b"]
            , ["--offline", "--network-demo"]
            , ["--offline", "--dial", "1.2.3.4:1"]
            , ["--network-demo", "--listen", "1.2.3.4:1"]
            , ["--listen", "1.2.3.4:1", "--listen", "1.2.3.4:2"]
            ]
            `shouldBe` [ (["--bogus"], Left (UnknownOption "--bogus"))
                       , (["--dial"], Left (MissingValue "--dial"))
                       , (["--listen"], Left (MissingValue "--listen"))
                       , (["a", "b"], Left (ExtraArgument "b"))
                       , (["--offline", "--network-demo"], Left ConflictingOptions)
                       , (["--offline", "--dial", "1.2.3.4:1"], Left ConflictingOptions)
                       , (["--network-demo", "--listen", "1.2.3.4:1"], Left ConflictingOptions)
                       , (["--listen", "1.2.3.4:1", "--listen", "1.2.3.4:2"], Left ConflictingOptions)
                       ]
    it "FR-BOOK-005 UX-004 parses owl status" $ do
        parseInvocation ["status"] `shouldBe` Right (StatusBook "." Nothing)
        parseInvocation ["status", "--book", "b"] `shouldBe` Right (StatusBook "b" Nothing)
        parseInvocation ["status", "x"] `shouldBe` Left (CommandUsage Status)
    it "UX-022 parses owl doctor" $ do
        parseInvocation ["doctor"] `shouldBe` Right (DoctorBook ".")
        parseInvocation ["doctor", "--book", "b"] `shouldBe` Right (DoctorBook "b")
        parseInvocation ["doctor", "x"] `shouldBe` Left (CommandUsage Doctor)
    it "UX-001 11.2 shows the usage for --help, -h and help" $
        map parseInvocation [["--help"], ["-h"], ["help"]] `shouldBe` replicate 3 (Right ShowHelp)

    describe "FR-HIS-001 FR-VER-001 6.14 owl log, owl label and owl diff" $ do
        it "parses the log with and without a target" $ do
            parseInvocation ["log"] `shouldBe` Right (HistoryBook "." (LogAction Nothing))
            parseInvocation ["log", "JNL-1", "--book", "b"]
                `shouldBe` Right (HistoryBook "b" (LogAction (Just "JNL-1")))
        it "parses attaching and listing labels" $ do
            parseInvocation ["label", "list"] `shouldBe` Right (HistoryBook "." LabelListAction)
            parseInvocation ["label", "v1"] `shouldBe` Right (HistoryBook "." (LabelAttachAction "v1" Nothing))
            parseInvocation ["label", "v1", "TX-ab"]
                `shouldBe` Right (HistoryBook "." (LabelAttachAction "v1" (Just "TX-ab")))
        it "parses a diff with one or two references and an accounting date" $ do
            parseInvocation ["diff", "v1"] `shouldBe` Right (HistoryBook "." (DiffAction "v1" Nothing Nothing))
            parseInvocation ["diff", "v1", "v2", "--as-of", "2026-03-31"]
                `shouldBe` Right (HistoryBook "." (DiffAction "v1" (Just "v2") (Just (fromGregorian 2026 3 31))))
        it "refuses extra arguments, unknown options and a malformed date" $
            map
                parseInvocation
                [ ["log", "a", "b"]
                , ["log", "--as-of", "2026-01-01"]
                , ["label"]
                , ["label", "a", "b", "c"]
                , ["diff"]
                , ["diff", "a", "b", "c"]
                , ["diff", "a", "--as-of", "yesterday"]
                , ["diff", "a", "--up"]
                ]
                `shouldBe` map
                    Left
                    [ CommandUsage Log
                    , CommandUsage Log
                    , CommandUsage Label
                    , CommandUsage Label
                    , CommandUsage Diff
                    , CommandUsage Diff
                    , CommandUsage Diff
                    , CommandUsage Diff
                    ]

    describe "10.3 操作の主体の指定（FR-ACT-003 FR-ACT-005）" do
        it "--actor と --approve を、記録する操作のどの位置でも受け取り、残りの引数の意味を変えない" do
            let
                plain = ["actor", "role", "Bob", "owner"]
            invocation <- either (fail . show) pure (parseInvocation plain)
            parseCommand (plain <> ["--approve"]) `shouldBe` Right (Subject Nothing True, invocation)
            parseCommand (["--actor", "Alice"] <> plain)
                `shouldBe` Right (Subject (Just "Alice") False, invocation)
            parseCommand plain `shouldBe` Right (usualSubject, invocation)
        it "UX-012 記録しない操作では、黙って捨てずに拒否する" do
            map
                parseCommand
                [ ["log", "--approve"]
                , ["check", "--actor", "Alice"]
                , ["actor", "list", "--approve"]
                , ["evidence", "search", "--approve"]
                ]
                `shouldSatisfy` all (either isUnused (const False))
        it "値のない --actor と、二度の指定を拒否する" do
            parseCommand ["close", "2027-01", "--actor"] `shouldBe` Left (MissingValue "--actor")
            parseCommand ["close", "2027-01", "--actor", "--approve"] `shouldBe` Left (MissingValue "--actor")
            parseCommand ["close", "2027-01", "--approve", "--approve"]
                `shouldBe` Left (DuplicateOption "--approve")
        it "AC-104 復旧で初期化する利用者とラベルを受け取り、ラベルだけの指定は使い方を示す" do
            parseInvocation ["peer", "recover", "--reset-passkey", "Alice", "--label", "new phone"]
                `shouldBe` Right (RecoverBook "." (Just (PasskeyResetInput "Alice" (Just "new phone"))))
            parseInvocation ["peer", "recover", "--label", "new phone"] `shouldBe` Left (CommandUsage Recover)
    where
        isUnused = \case
            UnusedOption _ -> True
            _ -> False
