-- | 起動の引数（設計書 11.7.1・9.9）：帳簿のフォルダと、通信の表示に何を流すか。
module Interface.CliSpec (spec) where

import Test.Hspec

import Domain.Membership (MemberRole (..))
import Interface.Cli


spec :: Spec
spec = describe "parseLaunch" $ do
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
    it "T6-02 treats an incomplete init as a command usage error" $
        parseInvocation ["init"] `shouldSatisfy` \case
            Left (CommandUsage _) -> True
            _ -> False
    it "T6-03 rejects unsupported migration targets before opening a book" $
        parseInvocation ["migrate", "--to", "3"] `shouldSatisfy` \case
            Left (CommandUsage _) -> True
            _ -> False
    it "T6-02 parses peer rotate-keys with an optional book folder" $ do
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
            parseInvocation ["peer", "recover"] `shouldBe` Right (RecoverBook ".")
            parseInvocation ["peer", "rotate-keys", "--book", "books"]
                `shouldBe` Right (RotateKeysBook "books")
