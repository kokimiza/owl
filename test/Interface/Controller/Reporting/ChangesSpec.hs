{- | 確定した記録の変わり方を読むコマンド（設計書 6.17.6 K11・6.17.8・6.17.9）を、実際の帳簿で動かす：
報告版の系譜（FR-RPT-026）・後発事象の日付（FR-RPT-027）・当期訂正と再開訂正（FR-COR-013）。
-}
module Interface.Controller.Reporting.ChangesSpec (spec) where

import Data.Foldable (for_, traverse_)
import Data.Text (Text)
import Test.Hspec

import Data.Text qualified as T

import Interface.Cli (Command (..), LaunchError (..), parseInvocation)
import Interface.Presenter.Book.Maintenance (Outcome (..))
import Support.Commands


type Run = [String] -> IO Outcome


must :: Run -> [String] -> IO Outcome
must run args = do
    outcome <- run args
    (args, outcomeExit outcome, said outcome) `shouldSatisfy` \(_, code, _) -> code == 0
    pure outcome


-- | 表示に含まれるべき語。
shows' :: Outcome -> [Text] -> Expectation
shows' outcome parts = for_ parts \part -> said outcome `shouldSatisfy` T.isInfixOf part


-- | 語をすべて含む行があること。
hasRow :: Outcome -> [Text] -> Expectation
hasRow outcome cells =
    said outcome `shouldSatisfy` any (\row -> all (`elem` T.words row) cells) . T.lines


purchaseOn :: Run -> String -> IO Outcome
purchaseOn run date =
    must
        run
        [ "add"
        , "仕入"
        , "--date"
        , date
        , "--desc"
        , "機材の購入"
        , "--line"
        , "1111:dr:100000"
        , "--line"
        , "2012:cr:100000"
        , "--treatment"
        , "有形固定資産計上"
        , "--reason"
        , "事業用の機材"
        ]


-- | 警告をすべて承認して締め、締めの ID を返す。
closeMonth :: Run -> String -> IO String
closeMonth run month = do
    checked <- run ["close", month, "--dry-run"]
    let
        checks = [T.unpack w | w <- T.words (said checked), T.isPrefixOf "CHK-" w]
    closed <- must run (["close", month] <> concat [["--ack", c <> "=確かめた"] | c <- checks])
    firstWord "CLS-" closed


spec :: Spec
spec = do
    describe "FR-RPT-026 owl report lineage" $ do
        it "FR-RPT-026 shows the original, the decision, the issue and what makes up each restated line" $
            withCommands \_ run -> do
                added <- purchaseOn run "2027-02-10"
                entry <- firstWord "JE-" added
                fact <- firstWord "EVT-" added
                report <- must run ["report", "finalize", "bs", "--as-of", "2027-02-28"] >>= firstWord "RPT-"
                _ <- must run ["report", "approve", report, "--date", "2027-03-05"]
                _ <-
                    must run $
                        ["report", "issue", report, "--date", "2027-03-10", "--channel", "submission"]
                            <> ["--recipient", "取引銀行", "--ref", "第1号", "--note", "書面で提出"]
                original <- must run ["report", "lineage", report]
                shows' original ["original version", "2027-03-05", "2027-03-10", "取引銀行", "第1号", "書面で提出"]
                _ <- must run ["period", "add-year", "--from", "2028-01-01", "--to", "2028-12-31"]
                mistake <-
                    must
                        run
                        ( ["assess", "error", entry, "--existed", "yes:届いていた", "--obtainable", "yes:読めた"]
                            <> ["--reasonable", "no:計上漏れ", "--conclusion", "prior", "--reason", "未払の計上漏れ"]
                        )
                        >>= firstWord "ASM-"
                _ <- must run ["assess", "confirm", mistake]
                weight <-
                    must
                        run
                        ( ["assess", "materiality", mistake, "--measure", "誤謬の金額:5000:税引前利益:0"]
                            <> ["--factor", "fraud:no:兆候なし", "--conclusion", "material", "--reason", "利益への影響"]
                        )
                        >>= firstWord "ASM-"
                _ <- must run ["assess", "confirm", weight]
                decision <-
                    must
                        run
                        ( ["decide", "new", fact, "--kind", "recognition", "--treatment", "費用計上", "--date", "2028-01-10"]
                            <> ["--line", "3001:dr:5000", "--line", "2012:cr:5000", "--reason", "計上漏れの訂正"]
                            <> ["--change", "error:" <> mistake, "--manual", "--desc", "過年度の計上漏れ", "--post"]
                            <> ["--effect", "FY2027:5110:5000", "--effect", "FY2027:2012:-5000"]
                        )
                        >>= firstWord "DEC-"
                restated <- must run ["report", "restate", report, "--decision", decision] >>= firstWord "RPT-"
                lineage <- must run ["report", "lineage", restated]
                shows'
                    lineage
                    ["restatement", T.pack report, T.pack decision, "計上漏れの訂正", "not approved", "not issued"]
                -- 交付した数値・仕訳からの金額・影響額・この版の数値
                hasRow lineage ["account:2012", "100,000", "5,000", "105,000"]
                hasRow lineage [T.pack decision, "account:2012", "5,000"]
                -- 金額のない行は省き、省いた件数を示す
                said lineage `shouldSatisfy` not . T.isInfixOf "account:1031"
                shows' lineage ["not shown: "]
                -- 修正した版ができても、元の版の数値は変わらない
                after' <- must run ["report", "lineage", report]
                said after' `shouldSatisfy` not . T.isInfixOf "105,000"
        it "FR-RPT-026 shows the reason of a reclassification, and no effects" $
            withCommands \_ run -> do
                _ <- purchaseOn run "2027-02-10"
                report <- must run ["report", "finalize", "bs", "--as-of", "2027-02-28"] >>= firstWord "RPT-"
                _ <- must run ["report", "approve", report, "--date", "2027-03-05"]
                _ <-
                    must run $
                        ["report", "issue", report, "--date", "2027-03-10", "--channel", "delivery", "--recipient", "出資者"]
                new <- must run ["report", "reclassify", report, "--reason", "表示の見直し"] >>= firstWord "RPT-"
                lineage <- must run ["report", "lineage", new]
                shows' lineage ["reclassification", "表示の見直し", T.pack report]
                said lineage `shouldSatisfy` not . T.isInfixOf "Period effects"
        it "11.6 refuses an unknown report and an option that does not exist" $
            withCommands \_ run -> do
                missing <- run ["report", "lineage", "RPT-ffffffff"]
                outcomeExit missing `shouldBe` 1
                parseInvocation ["report", "lineage"] `shouldBe` Left (CommandUsage Report)
                parseInvocation ["report", "lineage", "RPT-1", "--all"] `shouldBe` Left (CommandUsage Report)

    describe "FR-RPT-027 owl report subsequent" $ do
        it
            "FR-RPT-027 lists what occurred after the balance sheet date up to the approval, without classifying it"
            $ withCommands \_ run -> do
                -- 決算日の当日・翌日・承認日・承認日の翌日
                facts <-
                    traverse
                        (\date -> purchaseOn run date >>= firstWord "EVT-")
                        ["2027-02-28", "2027-03-01", "2027-03-05", "2027-03-06"]
                report <- must run ["report", "finalize", "bs", "--as-of", "2027-02-28"] >>= firstWord "RPT-"
                open <- must run ["report", "subsequent", report]
                shows' open ["2027-02-28", "not approved", "not classified"]
                _ <- must run ["report", "approve", report, "--date", "2027-03-05"]
                listed <- must run ["report", "subsequent", report]
                shows' listed ["2027-03-05", "機材の購入", "100,000"]
                let
                    occurred =
                        [ T.unpack w
                        | row <- T.lines (said listed)
                        , T.isInfixOf "occurred" row
                        , w <- T.words row
                        , T.isPrefixOf "EVT-" w
                        ]
                (facts, occurred) `shouldSatisfy` \case
                    ([_, second, third, _], found) -> found == [second, third]
                    _ -> False
        it
            "FR-RPT-027 keeps the list of an approved report when an event is revised or found later, and says so"
            $ withCommands \_ run -> do
                moved <- purchaseOn run "2027-03-02" >>= firstWord "EVT-"
                dropped <- purchaseOn run "2027-03-03" >>= firstWord "EVT-"
                reworded <- purchaseOn run "2027-03-03" >>= firstWord "EVT-"
                report <- must run ["report", "finalize", "bs", "--as-of", "2027-02-28"] >>= firstWord "RPT-"
                _ <- must run ["report", "approve", report, "--date", "2027-03-05"]
                let
                    fixedRows outcome =
                        takeWhile (not . T.isInfixOf "after the approval was recorded") (T.lines (said outcome))
                before' <- must run ["report", "subsequent", report]
                said before' `shouldNotSatisfy` T.isInfixOf "after the approval was recorded"
                _ <-
                    must
                        run
                        ( ["event", "revise", moved, "--correct", "--kind", "仕入", "--date", "2027-04-20"]
                            <> ["--desc", "機材の購入", "--amount", "100000", "--reason", "日付の誤り"]
                        )
                _ <- must run ["event", "retract", dropped, "--reason", "二重の記録"]
                _ <-
                    must
                        run
                        ( ["event", "revise", reworded, "--correct", "--kind", "仕入", "--date", "2027-03-03"]
                            <> ["--desc", "消耗品の購入", "--amount", "100000", "--reason", "摘要の誤り"]
                        )
                late <- purchaseOn run "2027-03-04" >>= firstWord "EVT-"
                after' <- must run ["report", "subsequent", report]
                let
                    ids = filter (T.isPrefixOf "EVT-") . concatMap T.words
                    note = T.unlines (drop (length (fixedRows after')) (T.lines (said after')))
                ids (fixedRows after') `shouldBe` ids (fixedRows before')
                shows' after' ["2027-03-02"]
                -- 一覧の摘要も、承認したときのまま
                T.unlines (fixedRows after') `shouldNotSatisfy` T.isInfixOf "消耗品の購入"
                T.lines note
                    `shouldSatisfy` any (\l -> all (`T.isInfixOf` l) [T.pack reworded, "date it occurred is the same"])
                for_ [T.pack moved, "2027-04-20", T.pack dropped, "retracted", T.pack late, "2027-03-04"] \part ->
                    note `shouldSatisfy` T.isInfixOf part
        it "FR-RPT-027 says so when nothing falls in the range" $
            withCommands \_ run -> do
                report <- must run ["report", "finalize", "bs", "--as-of", "2027-02-28"] >>= firstWord "RPT-"
                _ <- must run ["report", "approve", report, "--date", "2027-03-05"]
                listed <- must run ["report", "subsequent", report]
                shows' listed ["No events"]
        it "FR-RPT-027 refuses a report without a balance sheet date" $
            withCommands \_ run -> do
                report <-
                    must run ["report", "finalize", "pl", "--from", "2027-02-01", "--to", "2027-02-28"]
                        >>= firstWord "RPT-"
                refused <- run ["report", "subsequent", report]
                outcomeExit refused `shouldBe` 1
                shows' refused ["balance sheet", "owl report finalize bs"]

    describe "FR-COR-013 owl journal show" $ do
        it "K11 FR-COR-013 tells a correction in a later period from one after reopening, with the reason" $
            withCommands \_ run -> do
                first' <- purchaseOn run "2027-02-10" >>= firstWord "JE-"
                second <- purchaseOn run "2027-02-12" >>= firstWord "JE-"
                third <- purchaseOn run "2027-02-14" >>= firstWord "JE-"
                let
                    reversedOn entry date =
                        must run ["reverse", entry, "--date", date, "--reason", "誤り"]
                            >>= \outcome -> pure (filter (/= entry) (wordsWith "JE-" outcome))
                inOpen <- reversedOn first' "2027-02-20"
                _ <- closeMonth run "2027-01"
                close <- closeMonth run "2027-02"
                inLater <- reversedOn second "2027-03-05"
                _ <- must run ["period", "reopen", close, "--reason", "支払の誤り"]
                inReopened <- reversedOn third "2027-02-28"
                let
                    shown ids = T.unlines <$> traverse (\i -> said <$> must run ["journal", "show", i]) ids
                -- 後で締めても、訂正を記録したときに開いていた期間の訂正のまま
                open <- shown inOpen
                open `shouldSatisfy` T.isInfixOf "original entry was open"
                later <- shown inLater
                traverse_ (\part -> later `shouldSatisfy` T.isInfixOf part) ["later period", "2027-02"]
                reopened <- shown inReopened
                traverse_ (\part -> reopened `shouldSatisfy` T.isInfixOf part) ["reopened", T.pack close, "支払の誤り"]
                plain <- shown [first']
                plain `shouldSatisfy` not . T.isInfixOf "Correction timing"
