-- | 返済の条件の記録と照会を、実際の帳簿で動かす（設計書 6.34.7）。
module Interface.Controller.Contract.ScheduleSpec (spec) where

import Brick.Widgets.Core (textWidth)
import Data.Foldable (for_)
import Data.List (find)
import Data.Text (Text)
import System.FilePath ((</>))
import Test.Hspec

import Data.ByteString qualified as BS
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE

import Interface.Presenter.Book.Maintenance (Outcome (..))
import Support.Commands
import Support.TempDir (withTempDir)


addLoan :: String -> [String]
addLoan title = ["contract", "add", "--title", title, "--kind", "loan", "--from", "2027-01-31"]


termsOf :: String -> [String]
termsOf contract =
    [ "contract"
    , "terms"
    , contract
    , "--lent"
    , "--principal"
    , "1000000"
    , "--date"
    , "2027-01-31"
    , "--rate"
    , "3.65"
    ]
        <> [ "--repay"
           , "principal:250000"
           , "--first"
           , "2027-02-28"
           , "--due"
           , "month-end"
           , "--every"
           , "1"
           , "--times"
           , "4"
           ]
        <> ["--holiday", "keep", "--day-count", "365", "--count-ends", "last", "--count-to", "original"]
        <> ["--interest", "arrears", "--round", "down"]


-- | 300 万円を年 3% で、毎月 @payment@ 円ずつ 80 回で返す。
longLoan :: String -> String -> [String]
longLoan payment contract =
    [ "contract"
    , "terms"
    , contract
    , "--borrowed"
    , "--principal"
    , "3000000"
    , "--date"
    , "2027-01-31"
    , "--rate"
    , "3"
    ]
        <> [ "--repay"
           , "level:" <> payment
           , "--first"
           , "2027-02-28"
           , "--due"
           , "month-end"
           , "--every"
           , "1"
           , "--times"
           , "80"
           ]
        <> ["--holiday", "keep", "--day-count", "365", "--count-ends", "last", "--count-to", "original"]
        <> ["--interest", "arrears", "--round", "down"]


contains :: Text -> [Text] -> Expectation
contains shown parts = for_ parts \part -> (part, T.isInfixOf part shown) `shouldBe` (part, True)


idOf :: Outcome -> IO String
idOf outcome =
    case [w | w <- T.split (`elem` (" ()." :: String)) (said outcome), "CTR-" `T.isPrefixOf` w] of
        found : _ -> pure (T.unpack found)
        [] -> fail ("no contract ID: " <> T.unpack (said outcome))


spec :: Spec
spec = describe "6.34.7 owl schedule" $ do
    it "FR-SCH-009 answers when and how much first, then why, and says what it does not know" $
        withCommands \_ run -> do
            contract <- run (addLoan "運転資金の貸付") >>= idOf
            agreed <- run (termsOf contract)
            (outcomeExit agreed, said agreed) `shouldSatisfy` ((== 0) . fst)
            listed <- run ["schedule", "--as-of", "2027-03-01"]
            outcomeExit listed `shouldBe` 0
            contains
                (said listed)
                [ "運転資金の貸付"
                , "2027-03-31"
                , "252,325"
                , "750,000"
                , "Lent: JPY 750,000 in total (due within 1 year JPY 750,000, after that JPY 0)"
                , "Only payments marked paid are backed by an entry"
                ]
            shown <- run ["schedule", "show", contract, "--as-of", "2027-03-01"]
            contains
                (said shown)
                [ "Next: you receive JPY 252,325 on 2027-03-31 (Wed) (principal JPY 250,000, interest JPY 2,325)"
                , "Ends on 2027-05-31, 3 payment(s) to go"
                , "1 earlier due date(s) not shown"
                , "750,000 × 3.65% × 31/365 = 2,325"
                , "JPY 475 less than the payment before: principal 1,000,000 → 750,000, period 28 days → 31 days"
                , "Rate set by the original terms (TX-"
                , "--all"
                ]
    it "FR-SCH-002 shows every payment and the terms on request, and the reason for any one of them" $
        withCommands \_ run -> do
            contract <- run (addLoan "運転資金の貸付") >>= idOf
            _ <- run (termsOf contract)
            whole <- said <$> run ["schedule", "show", contract, "--as-of", "2027-03-01", "--all"]
            contains whole ["2027-02-28", "2027-05-31", "3.65%", "last day counted, first day not", "TX-"]
            for_ ["1", "2027-02-28"] \one -> do
                reasoned <- run ["schedule", "show", contract, "--payment", one]
                outcomeExit reasoned `shouldBe` 0
                contains (said reasoned) ["1,000,000 × 3.65% × 28/365 = 2,800"]
            for_ ["5", "0", "2027-03-01"] \missing -> do
                refused <- run ["schedule", "show", contract, "--payment", missing]
                (outcomeExit refused, T.isInfixOf (T.pack missing) (said refused)) `shouldBe` (1, True)
    it "UX-006 keeps a long schedule short, and its table within 80 columns" $
        withCommands \_ run -> do
            contract <- run (addLoan "設備の借入") >>= idOf
            _ <- run (longLoan "42000" contract)
            shown <- said <$> run ["schedule", "show", contract, "--as-of", "2027-03-01"]
            contains shown ["later payment(s) not shown"]
            length (T.lines shown) `shouldSatisfy` (< 45)
            maximum (0 : [textWidth l | l <- T.lines shown, "20" `T.isInfixOf` T.take 8 l])
                `shouldSatisfy` (<= 80)
    it "UX-010 shows what a change would do before recording it, and warns of a swollen last payment" $
        withCommands \_ run -> do
            contract <- run (addLoan "設備の借入") >>= idOf
            tried <- run (longLoan "30000" contract <> ["--dry-run"])
            outcomeExit tried `shouldBe` 0
            contains (said tried) ["Nothing was recorded", "The last payment is JPY"]
            none <- run ["schedule"]
            contains (said none) ["owl contract terms"]
            recorded <- run (longLoan "30000" contract)
            contains (said recorded) ["Repayment terms recorded", "The last payment is JPY"]
            listed <- run ["schedule"]
            contains (said listed) [T.pack contract <> ": ! The last payment is JPY"]
            fitting <- run (addLoan "別の借入") >>= idOf >>= run . longLoan "42000"
            T.isInfixOf "The last payment" (said fitting) `shouldBe` False
    it "a dry run refuses what recording would refuse" $
        withCommands \_ run -> do
            contract <- run (addLoan "設備の借入") >>= idOf
            refused <- run (longLoan "10" contract <> ["--dry-run"])
            outcomeExit refused `shouldBe` 1
            contains (said refused) ["E-SCH-016"]
    it "FR-SCH-005 shows each change with its day and reason" $
        withCommands \_ run -> do
            contract <- run (addLoan "運転資金の貸付") >>= idOf
            _ <- run (termsOf contract)
            amended <-
                run ["contract", "amend", contract, "--on", "2027-03-11", "--rate", "7.3", "--reason", "見直し"]
            outcomeExit amended `shouldBe` 0
            prepaid <-
                run
                    ( ["contract", "prepay", contract, "--on", "2027-03-31", "--amount", "100000", "--keep-payment"]
                        <> ["--pay-interest", "now", "--reason", "余裕"]
                    )
            outcomeExit prepaid `shouldBe` 0
            whole <- said <$> run ["schedule", "show", "運転資金", "--all"]
            contains
                whole
                ["2027-03-11  interest rate becomes 7.3%", "見直し", "prepayment of JPY 100,000", "余裕"]
            second <- said <$> run ["schedule", "show", "運転資金", "--payment", "2"]
            contains
                second
                [ "10/365 + 750,000 × 7.3% × 21/365"
                , "rate 3.65% → 3.65% (then 7.3%)"
                , "Rate set by the change on 2027-03-11 (reason: 見直し; TX-"
                ]
            past <- said <$> run ["schedule", "show", contract, "--as-of", "2027-03-10", "--all"]
            T.isInfixOf "7.3%" past `shouldBe` False
    it "asks for an ID when a word matches more than one contract, and explains an unknown one" $
        withCommands \_ run -> do
            for_ ["貸付 一", "貸付 二"] \title -> do
                _ <- run (addLoan title)
                pure ()
            none <- run ["schedule", "show", "貸付"]
            (outcomeExit none, T.isInfixOf "No contract with repayment terms" (said none)) `shouldBe` (1, True)
            empty <- run ["schedule"]
            (outcomeExit empty, T.isInfixOf "owl contract terms" (said empty)) `shouldBe` (0, True)
            contracts <- traverse (\title -> run (addLoan title) >>= idOf) ["貸付 三", "貸付 四"]
            for_ contracts (run . termsOf)
            several <- run ["schedule", "show", "貸付"]
            outcomeExit several `shouldBe` 1
            contains (said several) ("More than one" : map T.pack contracts)
    it "FR-SCH-009 writes the whole schedule to a new CSV file, and never over an existing one" $
        withCommands \_ run -> withTempDir \folder -> do
            contract <- run (addLoan "=運転資金の貸付") >>= idOf
            _ <- run (termsOf contract)
            let
                file = folder </> "schedule.csv"
            written <- run ["schedule", "show", contract, "--csv", file]
            outcomeExit written `shouldBe` 0
            contains (said written) ["Only payments marked paid are backed by an entry"]
            content <- TE.decodeUtf8 <$> BS.readFile file
            let
                rows = T.lines content
            length rows `shouldBe` 5
            contains content ["2027-03-31,false,250000,2325,252325,500000", "28/365 = 2,800", ",'=運転資金の貸付,"]
            again <- run ["schedule", "show", contract, "--csv", file]
            outcomeExit again `shouldBe` 4
            (TE.decodeUtf8 <$> BS.readFile file) `shouldReturn` content
    it "UX-012 explains a refusal with its code" $
        withCommands \_ run -> do
            contract <- run (addLoan "運転資金の貸付") >>= idOf
            _ <- run (termsOf contract)
            again <- run (termsOf contract)
            outcomeExit again `shouldBe` 1
            contains (said again) ["E-CTR-013", "owl contract amend"]
    it "FR-SCH-006 FR-SCH-007 drafts a payment, posts it, and shows it as paid with its entry and basis" $
        withCommands \_ run -> do
            contract <- run (addLoan "運転資金の貸付") >>= idOf
            _ <- run (termsOf contract)
            let
                settle options =
                    run
                        ( [ "contract"
                          , "settle"
                          , contract
                          , "--payment"
                          , "1"
                          , "--on"
                          , "2027-02-28"
                          , "--money"
                          , "1012"
                          , "--interest-account"
                          , "4101"
                          , "--principal-account"
                          , "1022"
                          ]
                            <> options
                        )
                payment = run ["schedule", "show", contract, "--as-of", "2027-03-01", "--payment", "1"]
            tried <- settle ["--dry-run"]
            contains (said tried) ["Nothing was recorded"]
            unmatched <- payment
            contains (said unmatched) ["no entry"]
            short <- settle ["--amount", "1000"]
            outcomeExit short `shouldBe` 1
            contains (said short) ["E-STL-010", "owl deadlines adopt-rules"]
            drafted <- settle []
            (outcomeExit drafted, said drafted) `shouldSatisfy` ((== 0) . fst)
            waiting <- payment
            contains (said waiting) ["Status: draft", "counted once posted", "Still to pay"]
            entry <-
                maybe (fail "no entry ID") (pure . T.unpack) (find ("JE-" `T.isPrefixOf`) (T.words (said drafted)))
            posted <- run ["post", entry]
            (outcomeExit posted, said posted) `shouldSatisfy` ((== 0) . fst)
            paid <- payment
            contains (said paid) ["Status: paid", T.pack entry, "basis: the contract"]
            summary <- run ["schedule", "show", contract, "--as-of", "2027-03-01"]
            contains (said summary) ["Past due dates: 1 (paid 1). Not confirmed: JPY 0"]
            again <- settle []
            contains (said again) ["E-STL-013", T.pack entry]
    it "FR-SCH-009 PS8 lists each loan payment once among the deadlines, until its entry is posted" $
        withCommands \_ run -> do
            contract <- run (addLoan "運転資金の貸付") >>= idOf
            _ <- run (termsOf contract)
            let
                listed options = run (["deadlines", "--from", "2027-02-01", "--to", "2027-04-01"] <> options)
                shown day outcome = length (filter (day `T.isPrefixOf`) (T.lines (said outcome)))
            unpaid <- listed []
            map (`shown` unpaid) ["2027-02-28", "2027-03-31", "2027-04-30"] `shouldBe` [1, 1, 0]
            contains (said unpaid) ["運転資金の貸付", "loan collection", "repayment schedule", T.pack contract]
            _ <- run ["deadlines", "adopt-rules"]
            drafted <-
                run
                    [ "contract"
                    , "settle"
                    , contract
                    , "--payment"
                    , "1"
                    , "--on"
                    , "2027-02-28"
                    , "--money"
                    , "1012"
                    , "--interest-account"
                    , "4101"
                    , "--principal-account"
                    , "1022"
                    ]
            waiting <- listed []
            map (`shown` waiting) ["2027-02-28", "2027-03-31"] `shouldBe` [1, 1]
            contains (said waiting) ["draft"]
            entry <-
                maybe (fail "no entry ID") (pure . T.unpack) (find ("JE-" `T.isPrefixOf`) (T.words (said drafted)))
            _ <- run ["post", entry]
            after' <- listed []
            map (`shown` after') ["2027-02-28", "2027-03-31"] `shouldBe` [0, 1]
            everything <- listed ["--all"]
            map (`shown` everything) ["2027-02-28", "2027-03-31"] `shouldBe` [1, 1]
            contains (said everything) ["paid"]
