-- | 分析軸と部門の登録・割当・集計を、実際の帳簿で動かす（設計書 6.24.1・6.24.2、FR-MGT-001・002）。
module Interface.Controller.Management.ClassificationSpec (spec) where

import Data.Foldable (for_)
import Data.Text (Text)
import Test.Hspec

import Data.Text qualified as T

import Interface.Presenter.Book.Maintenance (Outcome (..))
import Support.Commands


type Run = [String] -> IO Outcome


must :: Run -> [String] -> IO Outcome
must run args = do
    outcome <- run args
    (args, outcomeExit outcome, said outcome) `shouldSatisfy` \(_, code, _) -> code == 0
    pure outcome


refused :: Run -> [String] -> [Text] -> Expectation
refused run args parts = do
    outcome <- run args
    (args, outcomeExit outcome) `shouldBe` (args, 1)
    contains outcome parts


contains :: Outcome -> [Text] -> Expectation
contains outcome parts = for_ parts \part -> said outcome `shouldSatisfy` T.isInfixOf part


hasRow, hasNoRow :: Outcome -> [Text] -> Expectation
hasRow outcome cells = said outcome `shouldSatisfy` any (\row -> all (`elem` T.words row) cells) . T.lines
hasNoRow outcome cells = said outcome `shouldNotSatisfy` any (\row -> all (`elem` T.words row) cells) . T.lines


-- | 製品の軸（値は A と B）と、本部の下の営業・開発。
prepared :: Run -> IO ()
prepared run =
    for_
        [ ["dim", "add", "製品"]
        ,
            [ "dim"
            , "value"
            , "add"
            , "製品"
            , "--code"
            , "A"
            , "--name"
            , "箱"
            , "--from"
            , "2027-01-01"
            , "--to"
            , "2027-06-30"
            ]
        , ["dim", "value", "add", "製品", "--code", "B", "--name", "袋", "--from", "2027-01-01"]
        , ["dept", "add", "--code", "H", "--name", "本部", "--from", "2027-01-01"]
        , ["dept", "add", "--code", "S", "--name", "営業", "--from", "2027-01-01"]
        , ["dept", "add", "--code", "D", "--name", "開発", "--from", "2027-01-01"]
        ,
            [ "dept"
            , "hierarchy"
            , "adopt"
            , "--from"
            , "2027-01-01"
            , "--parent"
            , "S=H"
            , "--parent"
            , "D=H"
            , "--reason"
            , "組織図"
            ]
        ]
        (must run)


draft :: String -> String -> String -> [String]
draft day amount tags =
    ["journal", "new", "--date", day, "--desc", "消耗品", "--reason", "手入力"]
        <> ["--line", "5110:dr:" <> amount <> tags, "--line", "1012:cr:" <> amount]


posted :: Run -> [String] -> IO String
posted run new = do
    entry <- must run new >>= firstWord "JE-"
    _ <- must run ["post", entry]
    pure entry


year :: [String]
year = ["--account", "5110", "--from", "2027-01-01", "--to", "2027-12-31"]


spec :: Spec
spec = describe "6.24.1 6.24.2 owl dim, owl dept" do
    it "FR-MGT-001 lists the axes, their values and their periods" $ withCommands \_ run -> do
        none <- must run ["dim"]
        contains none ["owl dim add"]
        prepared run
        listed <- must run ["dim", "list"]
        contains listed ["製品"]
        hasRow listed ["A", "箱", "2027-01-01", "2027-06-30"]
        hasRow listed ["B", "袋", "2027-01-01"]
    it
        "MG1 FR-MGT-001 adds up an account by axis, with the unassigned part, to the account in the ledger"
        $ withCommands \_ run -> do
            prepared run
            _ <- posted run (draft "2027-02-01" "1000" ":製品=A:dept=営業")
            _ <- posted run (draft "2027-02-02" "300" ":製品=袋")
            _ <- posted run (draft "2027-02-03" "50" "")
            byProduct <- must run (["dim", "show", "製品"] <> year)
            hasRow byProduct ["A", "箱", "1,000", "1"]
            hasRow byProduct ["B", "袋", "300", "1"]
            hasRow byProduct ["(unassigned)", "50", "1"]
            contains byProduct ["Total: 1,350 yen"]
            byDepartment <- must run (["dim", "show", "dept"] <> year)
            hasRow byDepartment ["営業", "1,000"]
            hasRow byDepartment ["(unassigned)", "350", "2"]
            narrowed <-
                must run ["dim", "show", "製品", "--account", "5110", "--from", "2027-02-02", "--to", "2027-02-02"]
            contains narrowed ["Total: 300 yen"]
    it "FR-MGT-002 shows a credit account as a positive amount" $ withCommands \_ run -> do
        prepared run
        _ <-
            posted
                run
                [ "journal"
                , "new"
                , "--date"
                , "2027-02-01"
                , "--desc"
                , "売上"
                , "--reason"
                , "手入力"
                , "--line"
                , "1012:dr:700"
                , "--line"
                , "4001:cr:700:dept=営業"
                ]
        sales <-
            must run ["dept", "show", "--account", "4001", "--from", "2027-01-01", "--to", "2027-12-31"]
        hasRow sales ["営業", "700"]
        hasNoRow sales ["-700"]
    it "MG8 FR-MGT-002 rolls the departments up, and restates them only when asked" $ withCommands \_ run -> do
        prepared run
        _ <- posted run (draft "2027-02-01" "1000" ":dept=営業")
        _ <- posted run (draft "2027-02-02" "300" ":dept=D")
        _ <-
            must run ["dept", "hierarchy", "adopt", "--from", "2027-04-01", "--top", "開発", "--reason", "改組"]
        rolled <- must run (["dept", "show"] <> year)
        hasRow rolled ["本部", "1,300"]
        hasRow rolled ["営業", "1,000"]
        contains rolled ["in force on its accounting date", "Total: 1,300 yen"]
        restated <- must run (["dept", "show", "--restate", "2027-04-01"] <> year)
        hasRow restated ["本部", "1,000"]
        contains restated ["2027-04-01"]
    it "FR-MGT-002 adds up by office and department" $ withCommands \_ run -> do
        prepared run
        branch <-
            must
                run
                ["master", "office", "add", "--name", "支店", "--address", "大阪府大阪市", "--opened-on", "2027-01-01"]
                >>= firstWord "OFF-"
        _ <- posted run (draft "2027-02-01" "1000" (":office=" <> branch <> ":dept=営業"))
        crossed <- must run (["dept", "show", "--by-office"] <> year)
        hasRow crossed [T.pack branch, "支店", "営業", "1,000"]
        contains crossed ["Total: 1,000 yen"]
    it "FR-MGT-002 shows the hierarchy of a day, and the departments not in it" $ withCommands \_ run -> do
        prepared run
        _ <- must run ["dept", "add", "--code", "N", "--name", "新規", "--from", "2027-03-01"]
        shown <- must run ["dept", "--as-of", "2027-03-01"]
        contains shown ["2027-01-01: 組織図", "Not in the hierarchy", "N 新規"]
        hasNoRow shown ["2027-03-01", "新規", "DPT-"]
        contains shown ["  S 営業"]
        earlier <- must run ["dept", "tree", "--as-of", "2026-12-31"]
        contains earlier ["No hierarchy is in force"]
    it "MG4 FR-MGT-001 changes the assignment of a posted line, and keeps what it was and why" $ withCommands \_ run -> do
        prepared run
        entry <- posted run (draft "2027-02-01" "1000" ":製品=A:dept=営業")
        _ <- must run ["dim", "retag", entry <> "/1", "--dim", "製品=B", "--reason", "取り違え"]
        moved <- must run (["dim", "show", "製品"] <> year)
        hasRow moved ["B", "袋", "1,000"]
        hasRow moved [T.pack entry <> "/1", "A", "箱", "B", "袋", "取り違え"]
        -- 挙げなかった軸は変わらず、変わらない軸の集計には変更として出さない
        kept <- must run (["dim", "show", "dept"] <> year)
        hasRow kept ["営業", "1,000"]
        said kept `shouldNotSatisfy` T.isInfixOf "取り違え"
        _ <- must run ["dim", "retag", entry <> "/1", "--clear", "製品", "--reason", "共通の費用"]
        cleared <- must run (["dim", "show", "製品"] <> year)
        hasRow cleared ["(unassigned)", "1,000"]
        refused
            run
            ["dim", "retag", entry <> "/1", "--clear", "製品", "--reason", "x"]
            ["E-MGT-036", T.pack entry]
        refused run ["dim", "retag", entry <> "/9", "--dept", "D", "--reason", "x"] ["E-MGT-035"]
    it "MG4 refuses to reassign a draft, or to a value not usable on the day of the entry" $ withCommands \_ run -> do
        prepared run
        waiting <- must run (draft "2027-02-01" "1000" "") >>= firstWord "JE-"
        refused
            run
            ["dim", "retag", waiting <> "/1", "--dept", "D", "--reason", "x"]
            ["E-MGT-034", "owl journal edit-line"]
        entry <- posted run (draft "2027-07-01" "1000" "")
        refused run ["dim", "retag", entry <> "/1", "--dim", "製品=A", "--reason", "x"] ["E-MGT-037"]
        refused run ["dim", "retag", entry <> "/1", "--dept", "本部", "--reason", "x"] ["E-MGT-037"]
    it "MG2 FR-MGT-001 makes an axis required for an account from then on" $ withCommands \_ run -> do
        prepared run
        _ <- must run ["dim", "require", "5110", "dept", "required", "--reason", "部門別の予算"]
        contains' run ["dim"] ["required"]
        entry <- must run (draft "2027-02-01" "1000" "") >>= firstWord "JE-"
        refused run ["post", entry] ["E-MGT-001"]
        _ <- posted run (draft "2027-02-01" "1000" ":dept=営業")
        refused run ["dim", "require", "5110", "dept", "required", "--reason", "x"] ["E-MGT-038", "5110"]
    it "refuses a line that gives one axis twice" $ withCommands \_ run ->
        prepared run
            >> refused run (draft "2027-02-01" "1000" ":dept=営業:dept=開発") ["E-MGT-039", "営業"]
    it "names the department, the code or the day that is refused" $ withCommands \_ run -> do
        prepared run
        refused
            run
            ["dept", "add", "--code", "S", "--name", "x", "--from", "2027-01-01"]
            ["E-MGT-029", "code S"]
        _ <- must run ["dept", "close", "営業", "--on", "2027-06-30", "--reason", "統合"]
        refused run ["dept", "close", "営業", "--on", "2027-06-30", "--reason", "統合"] ["E-MGT-030", "S 営業"]
        refused
            run
            ["dept", "hierarchy", "adopt", "--from", "2027-01-01", "--top", "D", "--reason", "x"]
            ["E-MGT-033", "2027-01-01"]
    it "FR-MGT-001 stops an axis, changes a value, and shows both" $ withCommands \_ run -> do
        prepared run
        _ <- must run ["dim", "value", "change", "製品", "A", "--name", "大箱", "--no-end", "--reason", "改称"]
        renamed <- must run ["dim"]
        hasRow renamed ["A", "大箱"]
        hasNoRow renamed ["2027-06-30"]
        _ <- must run ["dim", "stop", "製品", "--reason", "使わない"]
        contains' run ["dim"] ["Out of use: 使わない"]
    where
        contains' run args parts = must run args >>= (`contains` parts)
