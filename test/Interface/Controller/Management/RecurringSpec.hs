-- | 定期取引の登録・下書き・照会を、実際の帳簿で動かす（設計書 6.24.3、FR-MGT-003）。
module Interface.Controller.Management.RecurringSpec (spec) where

import Data.Foldable (for_)
import Data.Text (Text)
import System.FilePath (takeDirectory, (</>))
import Test.Hspec

import Data.ByteString qualified as BS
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


hasNoRow :: Outcome -> [Text] -> Expectation
hasNoRow outcome cells =
    said outcome `shouldNotSatisfy` any (\row -> all (`elem` T.words row) cells) . T.lines


-- | 家賃 10 万円を、2027-01 から月末ごとに。
rent :: [String]
rent =
    [ "recurring"
    , "add"
    , "--desc"
    , "家賃"
    , "--every"
    , "month"
    , "--day"
    , "month-end"
    , "--from"
    , "2027-01-01"
    ]
        <> ["--line", "5110:dr:100000", "--line", "1012:cr:100000"]


withRent :: (FilePath -> Run -> String -> IO a) -> IO a
withRent body = withCommands \root run -> must run rent >>= firstWord "RCR-" >>= body root run


asOf :: String -> [String]
asOf day = ["--as-of", day]


spec :: Spec
spec = describe "6.24.3 FR-MGT-003 owl recurring" $ do
    it "FR-MGT-003 lists what is due, drafts one without posting it, and does not draft it twice" $
        withRent \_ run recurring -> do
            listed <- must run (["recurring"] <> asOf "2027-02-28")
            hasRow listed ["2027-01-31", T.pack recurring, "家賃", "100,000"]
            hasRow listed ["2027-02-28", T.pack recurring]
            contains listed ["owl recurring draft --due", "month end"]
            hasNoRow listed ["2027-03-31", "unprocessed"]
            entry <-
                must run ["recurring", "draft", recurring, "--on", "2027-01-31"] >>= firstWord "JE-"
            waiting <- must run (["recurring"] <> asOf "2027-02-28")
            hasRow waiting ["2027-01-31", T.pack entry]
            refused run ["recurring", "draft", recurring, "--on", "2027-01-31"] ["E-MGT-005", T.pack entry]
            _ <- must run ["post", entry]
            posted <- must run (["recurring"] <> asOf "2027-02-28")
            lacks posted ["2027-01-31"]
            detail <- must run (["recurring", "show", recurring] <> asOf "2027-02-28")
            hasRow detail ["2027-01-31", "posted", T.pack entry, "missing"]
            hasRow detail ["2027-02-28", "unprocessed"]
            contains detail ["TX-", "5110", "1012"]
    it "FR-MGT-003 FR-TRC-025 explains which occurrence an entry comes from" $
        withRent \_ run recurring -> do
            entry <- must run ["recurring", "draft", recurring, "--on", "2027-01-31"] >>= firstWord "JE-"
            explained <- must run ["explain", entry]
            contains explained [T.pack recurring, "occurrence of 2027-01-31"]
            lacks explained ["manual or opening entry"]
    it "FR-MGT-003 shows the next occurrences, and how many more follow within a year" $
        withRent \_ run recurring -> do
            detail <- must run (["recurring", "show", recurring] <> asOf "2027-02-28")
            hasRow detail ["2027-05-31", "upcoming"]
            lacks detail ["2027-06-30"]
            contains detail ["8 more"]
    it "FR-MGT-003 brings an occurrence back when its entry is reversed" $
        withRent \_ run recurring -> do
            entry <- must run ["recurring", "draft", recurring, "--on", "2027-01-31"] >>= firstWord "JE-"
            _ <- must run ["post", entry]
            _ <- must run ["reverse", entry, "--reason", "誤り", "--date", "2027-01-31"]
            back <- must run (["recurring"] <> asOf "2027-01-31")
            hasRow back ["2027-01-31", "unprocessed"]
            _ <- must run ["recurring", "draft", recurring, "--on", "2027-01-31"]
            pure ()
    it "FR-MGT-003 shows the evidence linked to the entry of an occurrence" $
        withRent \root run recurring -> do
            entry <- must run ["recurring", "draft", recurring, "--on", "2027-01-31"] >>= firstWord "JE-"
            _ <- must run ["post", entry]
            let
                document = takeDirectory root </> "receipt.pdf"
            BS.writeFile document "receipt"
            evidence <-
                must
                    run
                    ( ["evidence", "add", document, "--electronic", "--date", "2027-01-31", "--amount", "100000"]
                        <> ["--counterparty", "大家"]
                    )
                    >>= firstWord "EVD-"
            _ <- must run ["evidence", "link", evidence, entry]
            detail <- must run (["recurring", "show", recurring] <> asOf "2027-01-31")
            hasRow detail ["2027-01-31", T.pack evidence]
            lacks detail ["missing"]
    it "MG10 FR-MGT-003 a new amount applies from its first day and leaves the earlier entries" $
        withRent \_ run recurring -> do
            old <- must run ["recurring", "draft", recurring, "--on", "2027-01-31"] >>= firstWord "JE-"
            _ <-
                must
                    run
                    ( ["recurring", "change-amount", recurring, "--from", "2027-02-01", "--amount", "1=110000"]
                        <> ["--amount", "2=110000", "--reason", "契約の更新"]
                    )
            _ <- must run ["recurring", "draft", recurring, "--on", "2027-02-28"]
            detail <- must run (["recurring", "show", recurring] <> asOf "2027-02-28")
            hasRow detail ["2027-02-01", "110,000"]
            contains detail ["契約の更新"]
            hasRow detail ["2027-01-31", "100,000", T.pack old]
            hasRow detail ["2027-02-28", "110,000"]
            refused
                run
                ( ["recurring", "change-amount", recurring, "--from", "2027-03-01", "--amount", "1=1"]
                    <> ["--reason", "x"]
                )
                ["E-RCR-"]
    it "MG10 the history of amounts tells the whole amount, with the lines that did not change" $
        withCommands \_ run -> do
            recurring <-
                must
                    run
                    ( ["recurring", "add", "--desc", "家賃と共益費", "--every", "month", "--day", "1", "--from", "2027-01-01"]
                        <> ["--line", "5110:dr:90000", "--line", "5110:dr:5000", "--line", "1012:cr:95000"]
                    )
                    >>= firstWord "RCR-"
            _ <-
                must
                    run
                    ( ["recurring", "change-amount", recurring, "--from", "2027-02-01", "--amount", "2=8000"]
                        <> ["--amount", "3=98000", "--reason", "共益費の改定"]
                    )
            detail <- must run (["recurring", "show", recurring] <> asOf "2027-01-01")
            hasRow detail ["2027-02-01", "98,000", "共益費の改定"]
    it "PS8 names the contract it pays for, and refuses one that is not there" $
        withCommands \_ run -> do
            contract <-
                must run ["contract", "add", "--title", "事務所の賃貸借", "--from", "2027-01-01"] >>= firstWord "CTR-"
            recurring <- must run (rent <> ["--contract", contract]) >>= firstWord "RCR-"
            detail <- must run (["recurring", "show", recurring] <> asOf "2027-01-31")
            contains detail ["事務所の賃貸借", T.pack contract]
            unlinked <- must run rent >>= firstWord "RCR-"
            other <- must run (["recurring", "show", unlinked] <> asOf "2027-01-31")
            lacks other ["事務所の賃貸借"]
            missing <- run (rent <> ["--contract", "CTR-ffffffff"])
            outcomeExit missing `shouldBe` 1
    it "MG10 FR-MGT-003 stopping keeps the occurrences before that day" $
        withRent \_ run recurring -> do
            _ <- must run ["recurring", "stop", recurring, "--from", "2027-02-01", "--reason", "退去"]
            listed <- must run (["recurring"] <> asOf "2027-04-30")
            hasRow listed ["2027-01-31", T.pack recurring]
            lacks listed ["2027-02-28"]
            contains listed ["2027-02-01"]
            refused run ["recurring", "draft", recurring, "--on", "2027-02-28"] ["E-RCR-", "2027-02-01"]
            refused run ["recurring", "stop", recurring, "--from", "2027-02-01", "--reason", "x"] ["E-RCR-"]
            _ <- must run ["recurring", "draft", recurring, "--on", "2027-01-31"]
            detail <- must run (["recurring", "show", recurring] <> asOf "2027-04-30")
            contains detail ["退去"]
    it "FR-MGT-003 drafts everything due up to a day at once, and says which need an amount" $
        withRent \_ run recurring -> do
            power <-
                must
                    run
                    ( ["recurring", "add", "--desc", "電気代", "--every", "month", "--day", "20", "--from", "2027-01-01"]
                        <> ["--line", "5110:dr", "--line", "1012:cr"]
                    )
                    >>= firstWord "RCR-"
            made <- must run ["recurring", "draft", "--due", "--through", "2027-02-28"]
            length (wordsWith "JE-" made) `shouldBe` 2
            contains made [T.pack power, "2027-01-20", "2027-02-20"]
            listed <- must run (["recurring"] <> asOf "2027-02-28")
            hasRow listed ["2027-01-20", T.pack power, "unprocessed"]
            hasRow listed ["2027-01-31", T.pack recurring, "draft"]
            refused run ["recurring", "draft", power, "--on", "2027-01-20"] ["E-RCR-"]
            _ <-
                must
                    run
                    ["recurring", "draft", power, "--on", "2027-01-20", "--amount", "1=5000", "--amount", "2=5000"]
            refused run ["recurring", "draft", "--due", "--through", "2027-02-28"] ["E-RCR-"]
    it "FR-MGT-003 uses a journal template, and yearly occurrences" $
        withCommands \_ run -> do
            template <-
                must
                    run
                    ( ["master", "template", "add", "--name", "保険", "--desc", "火災保険"]
                        <> ["--line", "5110:dr:24000", "--line", "1012:cr:24000"]
                    )
                    >>= firstWord "TPL-"
            recurring <-
                must
                    run
                    ( ["recurring", "add", "--desc", "火災保険", "--every", "year", "--month", "2", "--day", "30"]
                        <> ["--from", "2027-01-01", "--to", "2028-12-31", "--template", template]
                    )
                    >>= firstWord "RCR-"
            detail <- must run (["recurring", "show", recurring] <> asOf "2028-02-29")
            hasRow detail ["2027-02-28", "24,000"]
            hasRow detail ["2028-02-29", "24,000"]
            contains detail [T.pack template]
    it "FR-MGT-003 refuses what cannot recur, and says so when there is nothing" $
        withCommands \_ run -> do
            empty' <- must run ["recurring"]
            contains empty' ["owl recurring add"]
            refused run (rent <> ["--to", "2026-12-31"]) ["E-RCR-"]
            refused run ["recurring", "draft", "RCR-00000000", "--on", "2027-01-31"] ["RCR-00000000"]
    it "FR-MGT-003 needs the schedule, the first day and either lines or a template" $
        for_
            [ ["recurring", "add", "--desc", "x", "--every", "month", "--day", "1", "--from", "2027-01-01"]
            , rent <> ["--template", "TPL-1"]
            , rent <> ["--month", "2"]
            , ["recurring", "draft", "RCR-1"]
            , ["recurring", "draft", "RCR-1", "--due"]
            , ["recurring", "stop", "RCR-1", "--reason", "x"]
            ]
            \args -> (args, parseInvocation args) `shouldBe` (args, Left (CommandUsage Recurring))
