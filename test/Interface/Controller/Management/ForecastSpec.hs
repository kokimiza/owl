-- | 資金繰り予測の照会を、実際の帳簿で動かす（設計書 6.24.7、FR-MGT-007）。
module Interface.Controller.Management.ForecastSpec (spec) where

import Data.Foldable (for_)
import Data.Text (Text)
import Data.Time.Calendar (fromGregorian)
import Test.Hspec

import Data.Text qualified as T

import Application.Port.Book.CreateBook (CreateBookRequest (..))
import Application.Port.Resolve.Input (OfficeRequest (..))
import Interface.Cli (Command (..), LaunchError (..), parseInvocation)
import Interface.Presenter.Book.Maintenance (Outcome (..))
import Support.AppFixtures (createRequest)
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


contains, lacks :: Outcome -> [Text] -> Expectation
contains outcome parts = for_ parts \part -> said outcome `shouldSatisfy` T.isInfixOf part
lacks outcome parts = for_ parts \part -> said outcome `shouldNotSatisfy` T.isInfixOf part


hasRow :: Outcome -> [Text] -> Expectation
hasRow outcome cells =
    said outcome `shouldSatisfy` any (\row -> all (`elem` T.words row) cells) . T.lines


-- | 取崩しは予定の日が来てから作るので、実際の時計より前に終わった 2024 年と 2025 年の帳簿を使う。
withPastYears :: (Run -> IO a) -> IO a
withPastYears body =
    withCommandsIn
        createRequest {
            cbYearStart = fromGregorian 2024 1 1
            , cbYearEnd = fromGregorian 2024 12 31
            , cbOffice = (cbOffice createRequest) {orOpenedOn = fromGregorian 2024 1 1}
            }
        \_ run -> do
            _ <- must run ["period", "add-year", "--from", "2025-01-01", "--to", "2025-12-31"]
            body run


-- | 現金 100 万円の元入れと、毎月末の家賃 9 万円（2025 年 2 月から）。
withRent :: (Run -> IO a) -> IO a
withRent body = withPastYears \run -> do
    entry <-
        must
            run
            ( ["journal", "new", "--date", "2025-01-10", "--desc", "元入れ", "--reason", "開業"]
                <> ["--line", "1011:dr:1000000", "--line", "3001:cr:1000000"]
            )
            >>= firstWord "JE-"
    _ <- must run ["post", entry]
    _ <-
        must
            run
            ( [ "recurring"
              , "add"
              , "--desc"
              , "家賃"
              , "--every"
              , "month"
              , "--day"
              , "month-end"
              , "--from"
              , "2025-02-01"
              ]
                <> ["--line", "5110:dr:90000", "--line", "1011:cr:90000"]
            )
    body run


spec :: Spec
spec = describe "6.24.7 FR-MGT-007 owl forecast" $ do
    it "shows the balance week by week with what was planned, and says it is not probabilistic yet" $
        withRent \run -> do
            outcome <- must run ["forecast", "--as-of", "2025-02-01", "--horizon", "5"]
            contains outcome ["2025-02-01", "1,000,000", "家賃: 1, -90,000", "Not enough training data"]
            hasRow outcome ["2025-02-22", "1,000,000"]
            hasRow outcome ["2025-03-01", "910,000"]
            hasRow outcome ["2025-03-08", "910,000"]
            lacks outcome ["2025-03-15"]
            named <- must run ["forecast", "run", "--as-of", "2025-02-01", "--horizon", "5"]
            said named `shouldBe` said outcome
    it "names the conditions of the calculation, so that it can be repeated" $
        withRent \run -> do
            outcome <- must run ["forecast", "--as-of", "2025-02-01", "--trials", "250", "--seed", "7"]
            contains outcome ["records up to ", "250 runs", "seed 7"]
    it "shows the models and the counterparties without claiming what was not verified" $
        withRent \run -> do
            validity <- must run ["forecast", "validate", "--as-of", "2025-02-01"]
            contains validity ["Discrete-time survival model", "Backtest: not run", "not used by default"]
            settlement <- must run ["forecast", "settlement", "--as-of", "2025-02-01"]
            contains settlement ["No counterparty has settled items yet"]
    it "refuses a day whose balance is not recorded yet" $
        withRent \run -> refused run ["forecast", "--as-of", "2999-01-01"] ["2999-01-01", "in the future"]
    it "refuses conditions that cannot be calculated" $
        for_
            [ ["--horizon", "0"]
            , ["--horizon", "105"]
            , ["--trials", "0"]
            , ["--trials", "100001"]
            , ["--horizon", "x"]
            , ["--seed", "x"]
            , ["tomorrow"]
            ]
            \args -> parseInvocation ("forecast" : args) `shouldBe` Left (CommandUsage Forecast)
