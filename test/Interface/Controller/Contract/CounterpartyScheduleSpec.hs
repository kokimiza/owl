-- | 相手方の返済予定表との照合を、実際の帳簿で動かす（設計書 6.34.4・6.34.7、FR-SCH-003）。
module Interface.Controller.Contract.CounterpartyScheduleSpec (spec) where

import Data.Foldable (for_)
import Data.Text (Text)
import System.FilePath (takeDirectory, (</>))
import Test.Hspec

import Data.ByteString qualified as BS
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE

import Interface.Cli (Command (..), LaunchError (..), parseInvocation)
import Interface.Presenter.Book.Maintenance (Outcome (..))
import Support.Commands


type Run = [String] -> IO Outcome


must :: Run -> [String] -> IO Outcome
must run args = do
    outcome <- run args
    (args, outcomeExit outcome, said outcome) `shouldSatisfy` \(_, code, _) -> code == 0
    pure outcome


contains, lacks :: Outcome -> [Text] -> Expectation
contains outcome parts = for_ parts \part -> said outcome `shouldSatisfy` T.isInfixOf part
lacks outcome parts = for_ parts \part -> said outcome `shouldNotSatisfy` T.isInfixOf part


hasRow :: Outcome -> [Text] -> Expectation
hasRow outcome cells =
    said outcome `shouldSatisfy` any (\row -> all (`elem` T.words row) cells) . T.lines


-- | 借入と、相手方の予定表の証憑。表を書いて記録する操作を渡す。
data Loan = Loan {
    loanRun :: Run
    , loanId :: String
    , evidenceId :: String
    , stating :: [String] -> [Text] -> IO Outcome
    -- ^ 足す引数と、見出しを除いた表の行
    }


-- | 100 万円を年 3.65% で借り、2027-02-28 から月末ごとに 25 万円ずつ 4 回で返す。
withLoan :: (Loan -> IO a) -> IO a
withLoan body = withCommands \root run -> do
    contract <-
        must run ["contract", "add", "--title", "運転資金の借入", "--kind", "loan", "--from", "2027-01-31"]
            >>= firstWord "CTR-"
    _ <-
        must run $
            ["contract", "terms", contract, "--borrowed", "--principal", "1000000", "--date", "2027-01-31"]
                <> ["--rate", "3.65", "--repay", "principal:250000", "--first", "2027-02-28", "--due", "month-end"]
                <> ["--every", "1", "--times", "4", "--holiday", "keep", "--day-count", "365"]
                <> ["--count-ends", "last", "--count-to", "original", "--interest", "arrears", "--round", "down"]
    let
        document = takeDirectory root </> "返済予定表.pdf"
        table = takeDirectory root </> "schedule.csv"
    BS.writeFile document "repayment schedule"
    evidence <-
        must
            run
            ( ["evidence", "add", document, "--electronic", "--date", "2027-02-01", "--amount", "0"]
                <> ["--counterparty", "青空銀行", "--kind", "contract"]
            )
            >>= firstWord "EVD-"
    body
        Loan {
            loanRun = run
            , loanId = contract
            , evidenceId = evidence
            , stating = \options rows -> do
                BS.writeFile table (TE.encodeUtf8 (T.unlines ("payment,due,principal,interest,balance" : rows)))
                run $
                    ["contract", "state-schedule", contract, "--evidence", evidence, "--file", table]
                        <> (if "--on" `elem` options then options else ["--on", "2027-02-01"] <> options)
            }


-- | 2 回目の利息だけが、計算（2,325 円）より 1 円多い。
theirs :: [Text]
theirs =
    [ "1,2027-02-28,250000,2800,750000"
    , "2,2027-03-31,250000,2326,500000"
    , "3,2027-04-30,250000,1500,250000"
    , "4,2027-05-31,250000,775,0"
    ]


shown :: Loan -> [String] -> IO Outcome
shown loan options = must (loanRun loan) (["schedule", "show", loanId loan] <> options)


spec :: Spec
spec = describe "6.34 FR-SCH-003 owl contract state-schedule" $ do
    it "PS9 FR-SCH-003 takes the counterparty's amounts as the plan and shows which payments differ" $
        withLoan \loan -> do
            recorded <- must (const (stating loan [] theirs)) []
            contains recorded [T.pack (loanId loan), "1 payment"]
            plan <- shown loan ["--all", "--as-of", "2027-02-01"]
            hasRow plan ["2", "2027-03-31", "252,326"]
            compared <- shown loan ["--compare", "--as-of", "2027-02-01"]
            hasRow compared ["2", "2,326", "2,325", "+1"]
            lacks compared ["2,800"]
            contains compared [T.pack (evidenceId loan), "does not say which one is wrong"]
            why <- shown loan ["--payment", "2", "--as-of", "2027-02-01"]
            contains why ["2,326", "2,325", T.pack (evidenceId loan)]
    it "PS9 FR-SCH-006 settles a payment with the counterparty's amounts" $
        withLoan \loan -> do
            _ <- must (const (stating loan [] theirs)) []
            _ <-
                must (loanRun loan) $
                    ["contract", "settle", loanId loan, "--payment", "2", "--on", "2027-03-31", "--money", "1012"]
                        <> ["--interest-account", "4101", "--principal-account", "1022"]
            settled <- shown loan ["--payment", "2", "--as-of", "2027-04-01"]
            contains settled ["counted once posted: interest JPY 2,326"]
    it
        "PS9 FR-SCH-005 calculates again once the terms change, until a new schedule"
        $ withLoan \loan -> do
            _ <-
                must (const (stating loan [] ["3,2027-04-30,250000,1501,250000", "4,2027-05-31,250000,776,0"])) []
            _ <-
                must (loanRun loan) $
                    ["contract", "amend", loanId loan, "--on", "2027-05-01", "--rate", "7.3", "--reason", "利率の見直し"]
            old <- shown loan ["--all", "--as-of", "2027-05-01"]
            hasRow old ["3", "2027-04-30", "251,501"]
            hasRow old ["4", "2027-05-31", "251,550"]
            contains old ["From payment 4", "owl contract state-schedule"]
            again <- must (const (stating loan ["--on", "2027-05-01"] ["4,2027-05-31,250000,1552,0"])) []
            lacks again ["From payment 4"]
            new <- shown loan ["--all", "--as-of", "2027-05-01"]
            hasRow new ["3", "2027-04-30", "251,501"]
            hasRow new ["4", "2027-05-31", "251,552"]
            -- 変更の前の時点では、前の予定表のまま
            before' <- shown loan ["--all", "--as-of", "2027-04-01"]
            hasRow before' ["4", "2027-05-31", "250,776"]
    it "PS3 FR-SCH-003 does not use a schedule before the day it was made" $
        withLoan \loan -> do
            _ <- must (const (stating loan ["--on", "2027-03-01"] theirs)) []
            before' <- shown loan ["--all", "--as-of", "2027-02-28"]
            hasRow before' ["2", "2027-03-31", "252,325"]
            after' <- shown loan ["--all", "--as-of", "2027-03-01"]
            hasRow after' ["2", "2027-03-31", "252,326"]
    it
        "FR-SCH-003 derives a balance that the schedule does not give"
        $ withLoan \loan -> do
            _ <-
                must (const (stating loan [] ["1,2027-02-28,\"249,000\",2800,", "2,2027-03-31,251000,2326,"])) []
            plan <- shown loan ["--all", "--as-of", "2027-02-01"]
            hasRow plan ["1", "251,800", "751,000"]
            hasRow plan ["2", "253,326", "500,000"]
    it "FR-SCH-003 withdraws a schedule recorded by mistake and does not withdraw it twice" $
        withLoan \loan -> do
            _ <- must (const (stating loan [] theirs)) []
            let
                withdrawing n =
                    loanRun loan ["contract", "withdraw-schedule", loanId loan, "--number", n, "--reason", "別の契約の表"]
            _ <- must (const (withdrawing "1")) []
            plan <- shown loan ["--all", "--as-of", "2027-02-01"]
            hasRow plan ["2", "2027-03-31", "252,325"]
            for_ ["1", "2"] \n -> do
                refused <- withdrawing n
                (n, outcomeExit refused) `shouldBe` (n, 1)
                contains refused ["E-CPS-"]
    it "FR-SCH-003 refuses a table that does not fit the plan, and records nothing" $
        withLoan \loan -> do
            for_
                [ (["5,2027-06-30,1,1,0"], "E-CPS-003")
                , (["2,2027-03-31,1,1,", "1,2027-02-28,1,1,"], "E-CPS-002")
                , (["1,2027-03-31,1,1,", "2,2027-02-28,1,1,"], "E-CPS-002")
                , (["1,2027-02-28,-1,1,"], "E-CPS-001")
                , (["1,2027-02-28,1,1,", "2,2027-02-30,1,1,"], "Row 3")
                , (["1,2027-02-28,1"], "Row 2")
                , ([], "no payments")
                ]
                \(rows, expected) -> do
                    refused <- stating loan [] rows
                    (rows, outcomeExit refused == 0) `shouldBe` (rows, False)
                    contains refused [expected]
            plan <- shown loan ["--compare", "--as-of", "2027-02-01"]
            contains plan ["No schedule from the counterparty"]
            tried <- must (const (stating loan ["--dry-run"] theirs)) []
            contains tried ["Nothing was recorded"]
            shown loan ["--compare", "--as-of", "2027-02-01"]
                >>= (`contains` ["No schedule from the counterparty"])
    it "FR-SCH-003 needs the document, its date and the table" $
        for_
            [ ["--evidence", "EVD-1", "--on", "2027-02-01"]
            , ["--evidence", "EVD-1", "--file", "a.csv"]
            , ["--on", "2027-02-01", "--file", "a.csv"]
            ]
            \options ->
                (options, parseInvocation (["contract", "state-schedule", "CTR-1"] <> options))
                    `shouldBe` (options, Left (CommandUsage Contract))
