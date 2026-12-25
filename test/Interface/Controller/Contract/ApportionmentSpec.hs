-- | 前払・前受の期間配分の記録と照会を、実際の帳簿で動かす（設計書 6.34.4・6.34.5、FR-SCH-008）。
module Interface.Controller.Contract.ApportionmentSpec (spec) where

import Data.Foldable (for_)
import Data.Text (Text)
import System.FilePath ((</>))
import Test.Hspec

import Data.ByteString qualified as BS
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE

import Interface.Cli (Command (..), LaunchError (..), parseInvocation)
import Interface.Presenter.Book.Maintenance (Outcome (..))
import Support.Commands
import Support.TempDir (withTempDir)


type Run = [String] -> IO Outcome


must :: Run -> [String] -> IO Outcome
must run args = do
    outcome <- run args
    (args, outcomeExit outcome, said outcome) `shouldSatisfy` \(_, code, _) -> code == 0
    pure outcome


contains, lacks :: Outcome -> [Text] -> Expectation
contains outcome parts = for_ parts \part -> said outcome `shouldSatisfy` T.isInfixOf part
lacks outcome parts = for_ parts \part -> said outcome `shouldNotSatisfy` T.isInfixOf part


-- | 語をすべて含む行があること。
hasRow :: Outcome -> [Text] -> Expectation
hasRow outcome cells =
    said outcome `shouldSatisfy` any (\row -> all (`elem` T.words row) cells) . T.lines


withInsurance :: (Run -> String -> IO a) -> IO a
withInsurance body = withCommands \_ run -> do
    contract <-
        must run ["contract", "add", "--title", "火災保険", "--kind", "insurance", "--from", "2027-04-01"]
            >>= firstWord "CTR-"
    body run contract


-- | 年払いの保険料 120,000 円。
premium :: String -> String -> String -> String -> [String]
premium contract total from to =
    ["contract", "apportion", contract, "--prepaid", "--total", total, "--from", from, "--to", to]
        <> ["--by", "month", "--round", "down"]


yearly :: String -> [String]
yearly contract = premium contract "120000" "2027-04-01" "2028-03-31"


shownAt :: String -> String -> [String]
shownAt contract day = ["schedule", "apportionment", contract, "--as-of", day]


spec :: Spec
spec = describe "6.34 FR-SCH-008 owl contract apportion" $ do
    it "PS7 FR-SCH-008 shows the amount of each month and what is left on a day" $
        withInsurance \run contract -> do
            recorded <- must run (yearly contract)
            contains recorded [T.pack contract, "1"]
            shown <- must run (shownAt contract "2027-12-31")
            contains shown ["120,000", "2027-04-01", "2028-03-31", "90,000", "30,000", "TX-"]
            hasRow shown ["2027-04-30", "10,000", "110,000", "1/12"]
            hasRow shown ["2028-03-31", "10,000", "0", "12/12"]
            -- 契約から計算した額で、元帳の残高ではない
            contains shown ["not the balance of the ledger"]
            listed <- must run ["schedule", "apportionments", "--as-of", "2027-12-31"]
            hasRow listed [T.pack contract, "90,000", "30,000"]
    it "FR-SCH-008 FR-SCH-009 divides what is left into one year and beyond" $
        withInsurance \run contract -> do
            _ <- must run (premium contract "360000" "2027-04-01" "2030-03-31")
            shown <- must run (shownAt contract "2028-03-31")
            contains shown ["Within one year: JPY 120,000", "beyond one year: JPY 120,000"]
            last' <- must run (shownAt contract "2029-03-31")
            contains last' ["Within one year: JPY 120,000", "beyond one year: JPY 0"]
    it
        "FR-SCH-008 keeps the amount left and the refund apart, and does not end it before the day it ended"
        $ withInsurance \run contract -> do
            _ <- must run (yearly contract)
            _ <-
                must
                    run
                    ( ["contract", "end-apportionment", contract, "--number", "1", "--on", "2027-10-01"]
                        <> ["--refund", "50000", "--reason", "建物の売却"]
                    )
            before' <- must run (shownAt contract "2027-09-30")
            contains before' ["Not yet allocated: JPY 60,000"]
            lacks before' ["建物の売却", "Ended"]
            hasRow before' ["2028-03-31", "10,000", "0", "12/12"]
            after' <- must run (shownAt contract "2027-10-01")
            contains after' ["Not yet allocated: JPY 0", "建物の売却", "60,000", "50,000", "10,000"]
            lacks after' ["2027-10-31"]
            twice <-
                run
                    ( ["contract", "end-apportionment", contract, "--number", "1", "--on", "2027-11-01"]
                        <> ["--refund", "0", "--reason", "二度目"]
                    )
            outcomeExit twice `shouldBe` 1
            contains twice ["E-APT-005"]
    it "FR-SCH-008 holds one apportionment a year, and a number is not used again" $
        withInsurance \run contract -> do
            _ <- must run (yearly contract)
            _ <-
                must
                    run
                    ["contract", "retract-apportionment", contract, "--number", "1", "--reason", "総額の打ち間違い"]
            _ <- must run (premium contract "126000" "2027-04-01" "2028-03-31")
            _ <- must run (premium contract "132000" "2028-04-01" "2029-03-31")
            several <- must run (shownAt contract "2027-12-31")
            contains several ["--number"]
            hasRow several ["2", "94,500", "31,500"]
            hasRow several ["3", "0", "132,000"]
            lacks several ["90,000"]
            second <- must run (shownAt contract "2027-12-31" <> ["--number", "2"])
            hasRow second ["2027-04-30", "10,500", "115,500", "1/12"]
            first' <- must run (shownAt contract "2027-12-31" <> ["--number", "1"])
            contains first' ["総額の打ち間違い"]
            lacks first' ["90,000"]
            missing <- run (shownAt contract "2027-12-31" <> ["--number", "9"])
            outcomeExit missing `shouldBe` 1
    it "FR-SCH-008 FR-SCH-009 finds the contract by its title and writes every month to a CSV file" $
        withTempDir \dir ->
            withInsurance \run contract -> do
                _ <- must run (yearly contract)
                let
                    file = dir </> "配分.csv"
                _ <- must run ["schedule", "apportionment", "火災", "--csv", file]
                rows <- T.lines . TE.decodeUtf8Lenient <$> BS.readFile file
                length (filter (T.isInfixOf (T.pack contract)) rows) `shouldBe` 12
                rows `shouldSatisfy` any (\row -> all (`T.isInfixOf` row) ["2027-04-30", "10000", "110000"])
    it "FR-SCH-008 shows the plan without recording it, and refuses months that do not fit" $
        withInsurance \run contract -> do
            tried <- must run (yearly contract <> ["--dry-run"])
            hasRow tried ["2027-04-30", "10,000", "110,000", "1/12"]
            none <- must run ["schedule", "apportionments"]
            lacks none [T.pack contract]
            midMonth <- run (premium contract "120000" "2027-04-15" "2028-04-14")
            outcomeExit midMonth `shouldBe` 1
            contains midMonth ["E-APT-001"]
    it "FR-SCH-008 never chooses the method, the rounding or the side" $
        for_
            [ ["--prepaid", "--total", "1", "--from", "2027-04-01", "--to", "2028-03-31", "--round", "down"]
            , ["--prepaid", "--total", "1", "--from", "2027-04-01", "--to", "2028-03-31", "--by", "day"]
            , ["--total", "1", "--from", "2027-04-01", "--to", "2028-03-31", "--by", "day", "--round", "down"]
            , ["--prepaid", "--received", "--total", "1", "--from", "2027-04-01", "--to", "2028-03-31"]
                <> ["--by", "day", "--round", "down"]
            ]
            \options ->
                (options, parseInvocation (["contract", "apportion", "CTR-1"] <> options))
                    `shouldBe` (options, Left (CommandUsage Contract))
    it "FR-SCH-008 parses each method, and needs a refund and a reason to end one" $ do
        for_ ["day", "month", "month-from-start", "month-from-next"] \method ->
            parseInvocation
                ( ["contract", "apportion", "CTR-1", "--received", "--total", "1", "--from", "2027-04-01"]
                    <> ["--to", "2028-03-31", "--by", method, "--round", "half-up"]
                )
                `shouldSatisfy` either (const False) (const True)
        for_
            [ ["contract", "end-apportionment", "CTR-1", "--number", "1", "--on", "2027-10-01", "--reason", "r"]
            , ["contract", "end-apportionment", "CTR-1", "--number", "1", "--on", "2027-10-01", "--refund", "0"]
            , ["contract", "retract-apportionment", "CTR-1", "--number", "1"]
            ]
            \args -> (args, parseInvocation args) `shouldBe` (args, Left (CommandUsage Contract))
