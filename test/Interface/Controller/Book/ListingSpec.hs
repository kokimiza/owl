-- | 記録を読むコマンド（設計書 11.2）を実際の帳簿で動かす。
module Interface.Controller.Book.ListingSpec (spec) where

import Data.Foldable (for_)
import Test.Hspec

import Data.Text qualified as T

import Interface.Cli (Command (..), LaunchError (..), parseInvocation)
import Interface.Presenter.Book.Maintenance (Outcome (..))
import Support.Commands


purchase :: String -> String -> [String]
purchase description amount =
    [ "add"
    , "仕入"
    , "--date"
    , "2027-02-10"
    , "--desc"
    , description
    , "--line"
    , "1111:dr:" <> amount
    , "--line"
    , "2012:cr:" <> amount
    , "--treatment"
    , "有形固定資産計上"
    , "--reason"
    , "事業用の機材"
    ]


spec :: Spec
spec = describe "11.2 記録を読むコマンド" $ do
    it "11.2 every list and table answers in a new book, with exit code 0" $
        withCommands \_ run ->
            for_
                [ ["review"]
                , ["items"]
                , ["account", "list"]
                , ["account", "tree"]
                , ["master", "list", "accounts"]
                , ["master", "office", "list"]
                , ["master", "counterparty", "list"]
                , ["master", "template", "list"]
                , ["period", "list"]
                , ["taxpayer", "show"]
                , ["taxpayer", "history"]
                , ["policy", "list"]
                , ["evidence", "list"]
                , ["import", "list"]
                , ["event", "list"]
                , ["event", "list", "--known-at", "2027-03-01"]
                , ["journal", "list"]
                , ["reconcile", "list"]
                , ["asset", "list"]
                , ["report", "list"]
                , ["report", "tb", "--period", "2027-02"]
                , ["report", "bs", "--to", "2027-02-28"]
                , ["report", "pl", "--period", "2027-02"]
                , ["report", "journal", "--period", "2027-02"]
                , ["report", "ledger", "1012", "--period", "2027-02"]
                , ["compliance", "status"]
                , ["compliance", "retention"]
                , ["compliance", "rules"]
                , ["close", "2027-01", "--dry-run"]
                , ["status"]
                ]
                \args -> do
                    outcome <- run args
                    (args, outcomeExit outcome, said outcome) `shouldSatisfy` \(_, code, text) -> code == 0 && not (T.null (T.strip text))
    it "NFR-I18-003 amounts have separators and a unit, and the trial balance explains its signs" $
        withCommands \_ run -> do
            _ <- run (purchase "機材の購入" "100000")
            tb <- said <$> run ["report", "tb", "--period", "2027-02"]
            for_ ["Amount (yen)", "100,000", "-100,000", "negative for credit"] \part -> T.isInfixOf part tb `shouldBe` True
            bs <- said <$> run ["report", "bs", "--to", "2027-02-28"]
            for_ [("Amount (yen)", True), ("-100,000", False), ("negative for credit", False)] \(part, wanted) ->
                (part, T.isInfixOf part bs) `shouldBe` (part, wanted)
    it "11.2 owl report ledger --as-of lists the entries up to that day" $
        withCommands \_ run -> do
            entry <- run (purchase "機材の購入" "100000") >>= firstWord "JE-"
            ledgerOn <-
                traverse (\day -> run ["report", "ledger", "2012", "--as-of", day]) ["2027-02-09", "2027-02-10"]
            map (wordsWith "JE-") ledgerOn `shouldBe` [[], [entry]]
    it "UX-013 owl find combines the conditions and shows only the records that match all of them" $
        withCommands \_ run -> do
            first <- run (purchase "機材の購入" "100000") >>= firstWord "JE-"
            second <- run (purchase "予備の機材" "30000") >>= firstWord "JE-"
            byAmount <- run ["find", "--kind", "journal", "--amount", "30000"]
            wordsWith "JE-" byAmount `shouldBe` [second]
            byText <- run ["find", "--kind", "journal", "--text", "機材の購入"]
            wordsWith "JE-" byText `shouldBe` [first]
            both <- run ["find", "--kind", "journal", "--text", "機材の購入", "--amount", "30000"]
            (outcomeExit both, wordsWith "JE-" both) `shouldBe` (0, [])
            byAccount <-
                run ["find", "--kind", "journal", "--account", "2012", "--from", "2027-02-01", "--to", "2027-02-28"]
            wordsWith "JE-" byAccount `shouldMatchList` [first, second]
            unknown <- run ["find", "--account", "9999"]
            (outcomeExit unknown, said unknown) `shouldSatisfy` \(code, text) -> code == 1 && T.isInfixOf "E-JNL-003" text
    it "FR-CLR-008 owl items lists what is left to pay, and leaves out a reversed entry" $
        withCommands \_ run -> do
            kept <- run (purchase "機材の購入" "100000") >>= firstWord "JE-"
            undone <- run (purchase "予備の機材" "30000") >>= firstWord "JE-"
            _ <- run ["reverse", undone, "--date", "2027-02-20", "--reason", "誤り"]
            open <- run ["items", "--as-of", "2027-03-31"]
            said open `shouldSatisfy` T.isInfixOf (T.pack kept)
            said open `shouldNotSatisfy` T.isInfixOf (T.pack undone)
            -- 取り消す前の時点では、まだ残っている
            earlier <- run ["items", "--as-of", "2027-02-15"]
            said earlier `shouldSatisfy` T.isInfixOf (T.pack undone)
    it "FR-DEC-007 owl review names each pending record with the command that settles it" $
        withCommands \_ run -> do
            draft <-
                run
                    [ "journal"
                    , "new"
                    , "--date"
                    , "2027-03-01"
                    , "--desc"
                    , "振替"
                    , "--line"
                    , "1111:dr:500"
                    , "--line"
                    , "2012:cr:500"
                    , "--reason"
                    , "手入力"
                    ]
                    >>= firstWord "JE-"
            review <- run ["review"]
            said review `shouldSatisfy` T.isInfixOf ("owl post " <> T.pack draft)
    it "FR-RPT-002 owl report tb balances and shows the amounts of the period" $
        withCommands \_ run -> do
            _ <- run (purchase "機材の購入" "100000")
            table <- run ["report", "tb", "--period", "2027-02"]
            said table `shouldSatisfy` T.isInfixOf "100,000"
            -- 期間の外の日を選ぶと、金額は現れない
            before' <- run ["report", "tb", "--period", "2027-01"]
            said before' `shouldNotSatisfy` T.isInfixOf "100,000"
            unknown <- run ["report", "tb", "--period", "2040-01"]
            outcomeExit unknown `shouldBe` 1
    it "FR-JNL-003 owl journal show gives the lines, and refuses the ID of another kind" $
        withCommands \_ run -> do
            added <- run (purchase "機材の購入" "100000")
            entry <- firstWord "JE-" added
            fact <- firstWord "EVT-" added
            shown <- run ["journal", "show", entry]
            (outcomeExit shown, said shown) `shouldSatisfy` \(code, text) -> code == 0 && T.isInfixOf "100,000" text
            wrong <- run ["journal", "show", fact]
            outcomeExit wrong `shouldBe` 1
    it "FR-MST-005 owl master template show gives the lines of the template" $
        withCommands \_ run -> do
            template <-
                run
                    [ "master"
                    , "template"
                    , "add"
                    , "--name"
                    , "家賃"
                    , "--desc"
                    , "事務所の家賃"
                    , "--line"
                    , "5113:dr:80000"
                    , "--line"
                    , "1012:cr:80000"
                    ]
                    >>= firstWord "TPL-"
            rows <- run ["master", "template", "list"]
            said rows `shouldSatisfy` T.isInfixOf (T.pack template)
            shown <- run ["master", "template", "show", template]
            (outcomeExit shown, said shown) `shouldSatisfy` \(code, text) -> code == 0 && T.isInfixOf "家賃" text && T.isInfixOf "80,000" text
    it "17.3 owl status --period names the month, and refuses one outside every fiscal year" $
        withCommands \_ run -> do
            february <- run ["status", "--period", "2027-02"]
            (outcomeExit february, said february) `shouldSatisfy` \(code, text) -> code == 0 && T.isInfixOf "2027-02" text
            (outcomeExit <$> run ["status", "--period", "2040-02"]) `shouldReturn` 1
    it "11.6 refuses a listing with an unknown option as a usage error" $ do
        parseInvocation ["find"] `shouldBe` Left (CommandUsage Find)
        parseInvocation ["items", "--nope", "1"] `shouldBe` Left (CommandUsage Items)
        parseInvocation ["report", "ledger", "1012", "--period", "2027-02", "--include-drafts"]
            `shouldBe` Left (CommandUsage Report)
        parseInvocation ["review", "x"] `shouldBe` Left (CommandUsage Review)
        parseInvocation ["find", "--date", "2027-01-01", "--from", "2027-01-01"]
            `shouldBe` Left (CommandUsage Find)
        parseInvocation ["find", "--from", "2027-02-01", "--to", "2027-01-01"]
            `shouldBe` Left (CommandUsage Find)
