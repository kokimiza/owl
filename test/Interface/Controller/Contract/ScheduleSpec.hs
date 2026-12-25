-- | 返済の条件の記録と照会を、実際の帳簿で動かす（設計書 6.34.7）。
module Interface.Controller.Contract.ScheduleSpec (spec) where

import Data.Foldable (for_)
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


contains :: Text -> [Text] -> Expectation
contains shown parts = for_ parts \part -> (part, T.isInfixOf part shown) `shouldBe` (part, True)


idOf :: Outcome -> IO String
idOf outcome =
    case [w | w <- T.split (`elem` (" ()." :: String)) (said outcome), "CTR-" `T.isPrefixOf` w] of
        found : _ -> pure (T.unpack found)
        [] -> fail ("no contract ID: " <> T.unpack (said outcome))


spec :: Spec
spec = describe "6.34.7 owl schedule" $ do
    it "FR-SCH-002 FR-SCH-009 answers when, how much and why, and says what it does not know" $
        withCommands \_ run -> do
            contract <- run (addLoan "運転資金の貸付") >>= idOf
            agreed <- run (termsOf contract)
            (outcomeExit agreed, said agreed) `shouldSatisfy` ((== 0) . fst)
            listed <- run ["schedule", "--as-of", "2027-03-01"]
            outcomeExit listed `shouldBe` 0
            contains (said listed) ["運転資金の貸付", "2027-03-31", "252,325", "750,000", "not matched"]
            shown <- run ["schedule", "show", contract, "--as-of", "2027-03-01"]
            contains
                (said shown)
                [ "JPY 1,000,000 on 2027-01-31"
                , "3.65%"
                , "last day counted, first day not"
                , "1,000,000 × 3.65% × 28/365 = 2,800"
                , "Next: 2027-03-31, JPY 252,325 (principal JPY 250,000, interest JPY 2,325)"
                , "TX-"
                ]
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
            shown <- said <$> run ["schedule", "show", "運転資金"]
            contains
                shown
                [ "2027-03-11  interest rate becomes 7.3%"
                , "見直し"
                , "prepayment of JPY 100,000"
                , "余裕"
                , "10/365 + 750,000 × 7.3% × 21/365"
                ]
            past <- said <$> run ["schedule", "show", contract, "--as-of", "2027-03-10"]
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
            contains (said written) ["not matched"]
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
