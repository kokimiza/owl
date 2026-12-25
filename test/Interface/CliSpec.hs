-- | 起動の引数（設計書 11.7.1・9.9）：帳簿のフォルダと、通信の表示に何を流すか。
module Interface.CliSpec (spec) where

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
import Domain.Membership (MemberRole (..))
import Domain.Shared.DateRange (mkDateRange)
import Interface.Catalog.Language (Language (..))
import Interface.Catalog.Launch (launchErrorText, usageText)
import Interface.Cli
import Interface.Cli.Operation
import Query.Export (ExportFormat (..))
import Query.Traceability (Direction (..), NodeKind (..), RelationKind (..))

import Domain.Actor.Registry qualified as ActorRegistry


spec :: Spec
spec = describe "parseLaunch" $ do
    it "UX-019 names an unknown command and shows usage in Japanese" $ do
        launchErrorText Japanese (UnknownCommand "unknowncmd")
            `shouldSatisfy` T.isInfixOf "unknowncmd"
        usageText Japanese `shouldSatisfy` T.isInfixOf "owl export inspection [--format json|text]"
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
    describe "owl serve and owl sync" $ do
        it "FR-SYN-009 listens on the LAN by default, for the book in the working folder" $ do
            parseInvocation ["serve"] `shouldBe` Right (ServeBook (Service "." "0.0.0.0:4433" []))
            parseInvocation ["sync", "start"] `shouldBe` Right (StartSync (Service "." "0.0.0.0:4433" []))
            parseInvocation ["sync", "stop"] `shouldBe` Right (StopSync ".")
            parseInvocation ["sync", "status"] `shouldBe` Right (ShowSync ".")
        it "takes the book, where to listen and whom to dial, in any order" $ do
            let
                service = Service "books" "127.0.0.1:5000" ["192.168.1.20:4433", "192.168.1.21:4433"]
                options =
                    [ "--dial"
                    , "192.168.1.20:4433"
                    , "--book"
                    , "books"
                    , "--listen"
                    , "127.0.0.1:5000"
                    , "--dial"
                    , "192.168.1.21:4433"
                    ]
            parseInvocation ("serve" : options) `shouldBe` Right (ServeBook service)
            parseInvocation ("sync" : "start" : options) `shouldBe` Right (StartSync service)
            parseInvocation ["sync", "stop", "--book", "books"] `shouldBe` Right (StopSync "books")
            parseInvocation ["sync", "status", "--book", "books"] `shouldBe` Right (ShowSync "books")
        it "reads back the options it hands to the process it starts" $ do
            let
                service = Service "books" "127.0.0.1:5000" ["192.168.1.20:4433", "192.168.1.21:4433"]
            parseInvocation (["serve", "--book", "books"] <> serviceOptions service)
                `shouldBe` Right (ServeBook service)
        it "refuses what it does not understand instead of opening a folder of that name" $ do
            map
                parseInvocation
                [ ["serve", "books"]
                , ["serve", "--offline"]
                , ["serve", "--listen"]
                , ["serve", "--book", "a", "--book", "b"]
                , ["serve", "--listen", "--dial"]
                ]
                `shouldBe` replicate 5 (Left (CommandUsage Serve))
            map
                parseInvocation
                [ ["sync"]
                , ["sync", "resolve"]
                , ["sync", "stop", "--dial", "1.2.3.4:1"]
                , ["sync", "status", "books"]
                , ["sync", "start", "--offline"]
                ]
                `shouldBe` replicate 5 (Left (CommandUsage Sync))
    describe "owl sync conflicts, resolve and quarantine" $ do
        it "FR-DST-008 parses conflicts with an optional book" $ do
            parseInvocation ["sync", "conflicts"] `shouldBe` Right (SyncConflicts ".")
            parseInvocation ["sync", "conflicts", "--book", "books"]
                `shouldBe` Right (SyncConflicts "books")
        it "FR-DST-008 parses resolve with keep, reason and book in any order" $ do
            parseInvocation ["sync", "resolve", "--keep", "TX-12345678", "--reason", "こちらを残す"]
                `shouldBe` Right (ResolveSync "." "TX-12345678" "こちらを残す")
            parseInvocation
                ["sync", "resolve", "--reason", "理由", "--book", "books", "--keep", "TX-12345678"]
                `shouldBe` Right (ResolveSync "books" "TX-12345678" "理由")
        it "FR-SYN-005 parses quarantine list and discard, with force only for discard" $ do
            parseInvocation ["sync", "quarantine"] `shouldBe` Right (SyncQuarantine "." Nothing False)
            parseInvocation ["sync", "quarantine", "--discard", "abc123", "--book", "books"]
                `shouldBe` Right (SyncQuarantine "books" (Just "abc123") False)
            parseInvocation ["sync", "quarantine", "--force", "--discard", "abc123"]
                `shouldBe` Right (SyncQuarantine "." (Just "abc123") True)
        it "refuses missing keep or reason, blank reasons and stray force" $
            map
                parseInvocation
                [ ["sync", "resolve", "--keep", "TX-1"]
                , ["sync", "resolve", "--reason", "理由"]
                , ["sync", "resolve", "--keep", "TX-1", "--reason", "  "]
                , ["sync", "resolve", "--keep", "TX-1", "--keep", "TX-2", "--reason", "理由"]
                , ["sync", "quarantine", "--force"]
                , ["sync", "quarantine", "--discard"]
                , ["sync", "conflicts", "books"]
                ]
                `shouldBe` replicate 7 (Left (CommandUsage Sync))
    describe "owl evidence fetch" $ do
        it "FR-EVD-011 parses fetch with from, dial, disk and book in any order" $ do
            parseInvocation ["evidence", "fetch", "EVD-12345678"]
                `shouldBe` Right (FetchEvidence "." Nothing "EVD-12345678" Nothing [])
            parseInvocation
                [ "evidence"
                , "fetch"
                , "EVD-12345678"
                , "--dial"
                , "192.168.1.20:4433"
                , "--from"
                , "PEER-12345678"
                , "--disk"
                , "disk"
                , "--dial"
                , "192.168.1.21:4433"
                , "--book"
                , "books"
                ]
                `shouldBe` Right
                    ( FetchEvidence
                        "books"
                        (Just "disk")
                        "EVD-12345678"
                        (Just "PEER-12345678")
                        ["192.168.1.20:4433", "192.168.1.21:4433"]
                    )
        it "FR-EVD-011 refuses a missing id, repeated options and extra arguments" $
            map
                parseInvocation
                [ ["evidence", "fetch"]
                , ["evidence", "fetch", "--from", "PEER-1"]
                , ["evidence", "fetch", "EVD-1", "extra"]
                , ["evidence", "fetch", "EVD-1", "--from", "PEER-1", "--from", "PEER-2"]
                , ["evidence", "fetch", "EVD-1", "--dial"]
                , ["evidence", "fetch", "EVD-1", "--bogus", "x"]
                ]
                `shouldBe` replicate 6 (Left (CommandUsage Evidence))
    describe "owl explore" $ do
        it "FR-SRH-001 takes the words to search for, in the working folder, with ten candidates by default" $
            parseInvocation ["explore", "コピー用紙"] `shouldBe` Right (ExploreBook "." "コピー用紙" 10)
        it "FR-SRH-005 takes the limit and the book in any order" $ do
            parseInvocation ["explore", "--limit", "5", "電気", "--book", "books"]
                `shouldBe` Right (ExploreBook "books" "電気" 5)
            parseInvocation ["explore", "--book", "books", "電気", "--limit", "50"]
                `shouldBe` Right (ExploreBook "books" "電気" 50)
        it "FR-SRH-005 leaves the range of the limit to the query, which explains it" $
            parseInvocation ["explore", "電気", "--limit", "0"] `shouldBe` Right (ExploreBook "." "電気" 0)
        it "FR-SRH-005 refuses a missing text, a second text, a bad limit and repeated options" $
            map
                parseInvocation
                [ ["explore"]
                , ["explore", "--limit", "5"]
                , ["explore", "a", "b"]
                , ["explore", "a", "--limit", "ten"]
                , ["explore", "a", "--limit"]
                , ["explore", "a", "--limit", "1", "--limit", "2"]
                , ["explore", "a", "--book", "x", "--book", "y"]
                , ["explore", "a", "--offline"]
                ]
                `shouldBe` replicate 8 (Left (CommandUsage Explore))
    describe "owl peer" $ do
        it "FR-MEM-001 parses invite with defaults and options" $ do
            parseInvocation ["peer", "invite"]
                `shouldBe` Right (Peers "." (InvitePeerAction Nothing Nothing Bookkeeper))
            parseInvocation
                [ "peer"
                , "invite"
                , "--role"
                , "viewer"
                , "--listen"
                , "0.0.0.0:5000"
                , "--address"
                , "192.168.1.12:5000"
                , "--book"
                , "books"
                ]
                `shouldBe` Right
                    (Peers "books" (InvitePeerAction (Just "0.0.0.0:5000") (Just "192.168.1.12:5000") Viewer))
        it "FR-MEM-001 parses join and hides the code in Show" $ do
            parseInvocation ["peer", "join", "owl-peer-invite/1.secret"]
                `shouldBe` Right (Peers "." (JoinPeerAction (SecretText "owl-peer-invite/1.secret")))
            show (SecretText "owl-peer-invite/1.secret") `shouldNotContain` "secret"
        it "FR-MEM-002 parses list, show, role and revoke" $ do
            parseInvocation ["peer", "list"] `shouldBe` Right (Peers "." ListPeersAction)
            parseInvocation ["peer", "show"] `shouldBe` Right (Peers "." (ShowPeerAction Nothing))
            parseInvocation ["peer", "show", "PEER-12345678"]
                `shouldBe` Right (Peers "." (ShowPeerAction (Just "PEER-12345678")))
            parseInvocation ["peer", "role", "PEER-12345678", "owner"]
                `shouldBe` Right (Peers "." (ChangePeerRoleAction "PEER-12345678" Owner))
            parseInvocation ["peer", "revoke", "PEER-12345678", "--reason", "紛失"]
                `shouldBe` Right (Peers "." (RevokePeerAction "PEER-12345678" "紛失"))
        it "FR-MEM-003 refuses unknown roles, missing reasons and unknown subcommands" $
            map
                parseInvocation
                [ ["peer"]
                , ["peer", "bogus"]
                , ["peer", "invite", "--role", "admin"]
                , ["peer", "invite", "--role"]
                , ["peer", "join"]
                , ["peer", "join", "a", "b"]
                , ["peer", "list", "extra"]
                , ["peer", "role", "PEER-1"]
                , ["peer", "role", "PEER-1", "admin"]
                , ["peer", "revoke", "PEER-1"]
                , ["peer", "revoke", "PEER-1", "--reason"]
                , ["peer", "list", "--book", "x", "--book", "y"]
                ]
                `shouldBe` replicate 12 (Left (CommandUsage Peer))
        it "keeps recover and rotate-keys" $ do
            parseInvocation ["peer", "recover"] `shouldBe` Right (RecoverBook "." Nothing)
            parseInvocation ["peer", "rotate-keys", "--book", "books"]
                `shouldBe` Right (RotateKeysBook "books")

    describe "owl actor / signin / signout / whoami（設計書 6.25.7）" $ do
        it "FR-ACT-001 parses setup, invite, join, list, show, role, retire, revoke and policy" $ do
            parseInvocation ["actor", "setup", "Alice"]
                `shouldBe` Right (Actors "." (SetupActorAction "Alice" False Nothing False))
            parseInvocation
                ["actor", "setup", "Alice", "--passkey", "--label", "phone", "--require-approval"]
                `shouldBe` Right (Actors "." (SetupActorAction "Alice" True (Just "phone") True))
            parseInvocation ["actor", "invite", "Bob", "--role", "owner"]
                `shouldBe` Right (Actors "." (InviteActorAction "Bob" ActorRegistry.Owner))
            parseInvocation ["actor", "invite", "--passkey-for", "ACT-12345678"]
                `shouldBe` Right (Actors "." (InvitePasskeyAction "ACT-12345678"))
            parseInvocation ["actor", "join", "owl-actor-invite/1.secret"]
                `shouldBe` Right
                    (Actors "." (JoinActorAction (SecretText "owl-actor-invite/1.secret") Nothing))
            parseInvocation ["actor", "list"] `shouldBe` Right (Actors "." ListActorsAction)
            parseInvocation ["actor", "show", "Alice"]
                `shouldBe` Right (Actors "." (ShowActorAction (Just "Alice")))
            parseInvocation ["actor", "role", "Alice", "member"]
                `shouldBe` Right (Actors "." (ChangeActorRoleAction "Alice" ActorRegistry.Member))
            parseInvocation ["actor", "retire", "Alice", "--reason", "退職"]
                `shouldBe` Right (Actors "." (RetireActorAction "Alice" "退職"))
            parseInvocation ["actor", "passkey", "revoke", "Alice", "phone", "--reason", "紛失"]
                `shouldBe` Right (Actors "." (RevokePasskeyAction "Alice" "phone" "紛失"))
            parseInvocation ["actor", "policy", "require"]
                `shouldBe` Right (Actors "." (ActorPolicyAction True))
            parseInvocation ["actor", "policy", "optional", "--book", "books"]
                `shouldBe` Right (Actors "books" (ActorPolicyAction False))
        it "FR-ACT-010 parses signin, signout and whoami" $ do
            parseInvocation ["signin"] `shouldBe` Right (SignInBook "." Nothing)
            parseInvocation ["signin", "Alice", "--book", "books"]
                `shouldBe` Right (SignInBook "books" (Just "Alice"))
            parseInvocation ["signout"] `shouldBe` Right (SignOutBook ".")
            parseInvocation ["whoami", "--book", "books"] `shouldBe` Right (WhoAmIBook "books")
        it "FR-ACT-001 refuses unknown subcommands, roles and missing reasons" $
            map
                parseInvocation
                [ ["actor"]
                , ["actor", "bogus"]
                , ["actor", "setup"]
                , ["actor", "invite", "Bob", "--role", "admin"]
                , ["actor", "retire", "Alice"]
                , ["actor", "passkey", "revoke", "Alice", "phone"]
                , ["actor", "policy", "sometimes"]
                , ["actor", "list", "--passkey"]
                ]
                `shouldBe` replicate 8 (Left (CommandUsage Actor))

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
                                    [ LineRequest "1111" Debit 500 Nothing Nothing Nothing Nothing Nothing
                                    , LineRequest
                                        "2012"
                                        Credit
                                        500
                                        (Just "CP-1")
                                        (Just (fromGregorian 2027 3 31))
                                        Nothing
                                        Nothing
                                        (Just "SUB-1")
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
