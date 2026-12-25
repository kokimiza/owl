-- | 期首の取崩しの予定・下書き・取りやめを、実際の帳簿で動かす（設計書 6.24.4、FR-MGT-004）。
module Interface.Controller.Management.ReversalSpec (spec) where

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


-- | 12 月分の電気代 3 万円の見越。
accrual :: [String] -> [String]
accrual options =
    ["journal", "new", "--date", "2024-12-31", "--desc", "電気代の見越", "--reason", "決算整理"]
        <> ["--line", "5110:dr:30000", "--line", "2012:cr:30000"]
        <> options


posted :: Run -> [String] -> IO String
posted run options = do
    entry <- must run (accrual options) >>= firstWord "JE-"
    _ <- must run ["post", entry]
    pure entry


spec :: Spec
spec = describe "6.24.4 FR-MGT-004 owl reversal" $ do
    it "MG11 MG12 drafts what is due without posting it, once, and ties both entries together" $
        withPastYears \run -> do
            entry <- posted run ["--reverse-on", "next-year"]
            early <- must run ["reversal", "--as-of", "2024-12-31"]
            hasRow early ["2025-01-01", T.pack entry, "30,000", "upcoming"]
            contains early ["Nothing is waiting"]
            waiting <- must run ["reversal"]
            hasRow waiting ["2025-01-01", T.pack entry, "unprocessed"]
            contains waiting ["owl reversal draft --due"]
            takedown <- must run ["reversal", "draft", "--due"] >>= firstWord "JE-"
            drafted <- must run ["reversal", "list"]
            hasRow drafted ["2025-01-01", T.pack entry, "draft", T.pack takedown]
            refused run ["reversal", "draft", entry] ["E-MGT-006", T.pack takedown]
            again <- run ["reversal", "draft", "--due"]
            outcomeExit again `shouldBe` 1
            _ <- must run ["post", takedown]
            settled <- must run ["reversal"]
            hasRow settled [T.pack entry, "posted", T.pack takedown]
            contains settled ["Nothing is waiting"]
            shown <- must run ["journal", "show", takedown]
            contains shown ["2025-01-01", "5110", "2012", "30,000"]
    it "FR-MGT-004 says in both entries that one is the start-of-period reversal of the other" $
        withPastYears \run -> do
            entry <- posted run ["--reverse-on", "next-year"]
            takedown <- must run ["reversal", "draft", entry] >>= firstWord "JE-"
            _ <- must run ["post", takedown]
            forward <- must run ["explain", takedown]
            contains forward [T.pack entry, "start-of-period reversal"]
            lacks forward ["reverses"]
            backward <- must run ["explain", entry]
            contains backward [T.pack takedown, "start-of-period reversal"]
    it "MG13 FR-MGT-004 keeps the accrual from being reversed under a posted reversing entry" $
        withPastYears \run -> do
            entry <- posted run ["--reverse-on", "next-year"]
            takedown <- must run ["reversal", "draft", entry] >>= firstWord "JE-"
            _ <- must run ["post", takedown]
            refused
                run
                ["reverse", entry, "--date", "2025-01-01", "--reason", "誤り"]
                ["E-JNL-030", T.pack takedown]
            _ <- must run ["reverse", takedown, "--date", "2025-01-01", "--reason", "誤り"]
            _ <- must run ["reverse", entry, "--date", "2025-01-01", "--reason", "金額の誤り"]
            listed <- must run ["reversal"]
            hasRow listed [T.pack entry, "withdrawn", "金額の誤り"]
            refused run ["reversal", "draft", entry] ["E-MGT-018"]
    it "MG13 FR-MGT-004 shows a draft left behind when the accrual is reversed, and refuses to post it" $
        withPastYears \run -> do
            entry <- posted run ["--reverse-on", "next-year"]
            takedown <- must run ["reversal", "draft", entry] >>= firstWord "JE-"
            _ <- must run ["reverse", entry, "--date", "2025-01-01", "--reason", "誤り"]
            listed <- must run ["reversal"]
            hasRow listed [T.pack entry, "withdrawn", T.pack takedown]
            contains listed ["owl journal discard"]
            refused run ["post", takedown] ["E-JNL-031", T.pack entry]
            _ <- must run ["journal", "discard", takedown]
            cleared <- must run ["reversal"]
            contains cleared ["Nothing is waiting"]
    it "MG13 FR-MGT-004 a correction does not inherit the plan: it is given again" $
        withPastYears \run -> do
            original <- posted run ["--reverse-on", "next-year"]
            let
                amend entry amount options =
                    [ "amend"
                    , entry
                    , "--method"
                    , "correct"
                    , entry
                    , "--kind"
                    , "measurement"
                    , "--treatment"
                    , "correction"
                    , "--manual"
                    ]
                        <> ["--change", "none"]
                        <> ["--date", "2024-12-31", "--reason", "請求書の額", "--desc", "電気代の見越", "--post"]
                        <> ["--line", "5110:dr:" <> amount, "--line", "2012:cr:" <> amount]
                        <> options
            corrected <-
                must run (amend original "32000" ["--reverse-on", "next-year"])
                    >>= maybe (fail "no new entry") pure . otherThan [original] . wordsWith "JE-"
            listed <- must run ["reversal"]
            hasRow listed [T.pack original, "withdrawn"]
            hasRow listed [T.pack corrected, "32,000", "unprocessed"]
            again <-
                must run (amend corrected "33000" [])
                    >>= maybe (fail "no new entry") pure . otherThan [original, corrected] . wordsWith "JE-"
            last' <- must run ["reversal"]
            hasRow last' [T.pack corrected, "withdrawn"]
            lacks last' [T.pack again]
    it "FR-MGT-004 withdraws a plan with its reason and leaves the entry" $
        withPastYears \run -> do
            entry <- posted run ["--reverse-on", "2025-01-15"]
            _ <- must run ["reversal", "withdraw", entry, "--reason", "請求書で直接記帳した"]
            listed <- must run ["reversal"]
            hasRow listed ["2025-01-15", T.pack entry, "withdrawn", "請求書で直接記帳した"]
            refused run ["reversal", "withdraw", entry, "--reason", "x"] ["E-MGT-018"]
            refused run ["reversal", "draft", entry] ["E-MGT-018"]
    it "FR-MGT-004 leaves out what falls in a period that is not open, and names it" $
        withPastYears \run -> do
            outside <- posted run ["--reverse-on", "2026-01-01"]
            refused run ["reversal", "draft", "--due"] ["E-MGT-020", T.pack outside]
            within <-
                must
                    run
                    ( ["journal", "new", "--date", "2024-12-30", "--desc", "x", "--reason", "x"]
                        <> ["--line", "5110:dr:1", "--line", "2012:cr:1", "--reverse-on", "next-period"]
                    )
                    >>= firstWord "JE-"
            _ <- must run ["post", within]
            made <- must run ["reversal", "draft", "--due"]
            contains made ["2026-01-01", T.pack outside]
            listed <- must run ["reversal"]
            hasRow listed ["2025-01-01", T.pack within, "draft"]
            hasRow listed ["2026-01-01", T.pack outside, "unprocessed"]
    it "FR-MGT-004 refuses a plan that is not later than the entry, and one without a fiscal year" $
        withPastYears \run -> do
            refused run (accrual ["--reverse-on", "2024-12-31"]) ["E-JNL-029"]
            refused
                run
                ( [ "journal"
                  , "new"
                  , "--date"
                  , "2023-12-31"
                  , "--desc"
                  , "x"
                  , "--reason"
                  , "x"
                  , "--reverse-on"
                  , "next-year"
                  ]
                    <> ["--line", "5110:dr:1", "--line", "2012:cr:1"]
                )
                ["E-SHR-011", "2023-12-31"]
            plain <- posted run []
            refused run ["reversal", "draft", plain] ["E-MGT-015"]
            empty' <- must run ["reversal"]
            contains empty' ["--reverse-on"]
    it "FR-MGT-004 the reversal command needs one entry or --due, and a reason to withdraw" $
        for_
            [ ["reversal", "draft"]
            , ["reversal", "draft", "JE-1", "--due"]
            , ["reversal", "withdraw", "JE-1"]
            , ["reversal", "list", "JE-1"]
            ]
            \args -> (args, parseInvocation args) `shouldBe` (args, Left (CommandUsage Reversal))
    where
        otherThan known ids = case filter (`notElem` known) ids of
            x : _ -> Just x
            [] -> Nothing
