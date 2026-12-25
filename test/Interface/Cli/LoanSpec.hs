-- | 返済の条件を記録するコマンドの構文（設計書 6.34、DEC-045）。
module Interface.Cli.LoanSpec (spec) where

import Control.Monad (guard)
import Data.Foldable (for_)
import Data.Maybe (isNothing)
import Data.Time.Calendar (fromGregorian)
import Test.Hspec

import Application.Port.Contract.AgreeTerms (AgreeTermsRequest (..))
import Application.Port.Contract.AmendTerms (AmendTermsRequest (..))
import Application.Port.Contract.RecordPrepayment (RecordPrepaymentRequest (..))
import Application.Port.Contract.TermsInput
import Domain.Contract.Schedule
import Interface.Cli.Loan
import Support.Loan (loanTerms)


-- | 値を取るオプションと値。
type Options = [(String, String)]


basics, dues, convention :: Options
basics =
    [ ("--principal", "1000000")
    , ("--date", "2027-01-31")
    , ("--rate", "3.65")
    , ("--repay", "principal:250000")
    ]
dues =
    [ ("--first", "2027-02-28")
    , ("--due", "month-end")
    , ("--every", "1")
    , ("--times", "4")
    , ("--holiday", "keep")
    ]
convention =
    [ ("--day-count", "365")
    , ("--count-ends", "last")
    , ("--count-to", "original")
    , ("--interest", "arrears")
    , ("--round", "down")
    ]


reading :: [String] -> Options -> Maybe LoanAction
reading leading options = do
    result <- loanCommand (leading <> concat [[k, v] | (k, v) <- options])
    (attempt, action) <- snd <$> result
    action <$ guard (attempt == Record)


terms :: Options -> Maybe LoanAction
terms = reading ["terms", "CTR-1", "--lent"]


spec :: Spec
spec = describe "6.34 返済の条件の構文" $ do
    it "FR-SCH-001 reads the terms, with the rate as an exact decimal" $
        terms (basics <> dues <> convention)
            `shouldBe` Just (AgreeTermsAction (AgreeTermsRequest "CTR-1" loanTerms))
    it "DEC-045 refuses terms that leave out any choice, instead of filling in a default" $
        for_ (map fst (basics <> dues <> convention)) \missing ->
            (missing, terms (filter ((/= missing) . fst) (basics <> dues <> convention)))
                `shouldSatisfy` (isNothing . snd)
    it "DEC-045 copies a convention only when a contract is named, and not together with a stated one" $ do
        terms (basics <> dues <> [("--same-as", "CTR-0")])
            `shouldBe` Just
                (AgreeTermsAction (AgreeTermsRequest "CTR-1" loanTerms {tiConvention = CopiedConvention "CTR-0"}))
        for_ convention \one -> terms (basics <> dues <> [("--same-as", "CTR-0"), one]) `shouldBe` Nothing
    it "takes exactly one of --lent and --borrowed" $ do
        reading ["terms", "CTR-1"] (basics <> dues <> convention) `shouldBe` Nothing
        reading ["terms", "CTR-1", "--lent", "--borrowed"] (basics <> dues <> convention) `shouldBe` Nothing
    it "counts whole months without asking for the ends of the period" $ do
        let
            monthly = [("--day-count", "monthly-365"), ("--round", "down"), ("--interest", "arrears")]
        terms (basics <> dues <> monthly) `shouldSatisfy` (not . isNothing)
        terms (basics <> dues <> monthly <> [("--count-ends", "both")]) `shouldBe` Nothing
    it "refuses rates that are not plain decimals" $
        for_ ["-1", "3,65", "1e2", ".5", "3.", "", "three"] \rate ->
            (rate, terms (("--rate", rate) : filter ((/= "--rate") . fst) (basics <> dues <> convention)))
                `shouldBe` (rate, Nothing)
    it "FR-SCH-005 amends one kind of terms at a time, with a day and a reason" $ do
        let
            amend = reading ["amend", "CTR-1"]
            when' = [("--on", "2027-03-01"), ("--reason", "見直し")]
        amend (when' <> [("--rate", "2")])
            `shouldBe` Just
                (AmendTermsAction (AmendTermsRequest "CTR-1" (fromGregorian 2027 3 1) (NewRate (2 / 100)) "見直し"))
        amend (when' <> filter ((/= "--interest") . fst) convention) `shouldSatisfy` (not . isNothing)
        amend (when' <> dues) `shouldSatisfy` (not . isNothing)
        amend when' `shouldBe` Nothing
        amend (when' <> [("--rate", "2"), ("--repay", "maturity")]) `shouldBe` Nothing
        amend (when' <> drop 1 dues) `shouldBe` Nothing
        for_ when' \(missing, _) -> amend (("--rate", "2") : filter ((/= missing) . fst) when') `shouldBe` Nothing
    it "DEC-045 asks, for each prepayment, for its effect and when its interest is paid" $ do
        let
            options =
                [("--on", "2027-02-28"), ("--amount", "300000"), ("--pay-interest", "next-due"), ("--reason", "余裕")]
            request reduced = RecordPrepaymentRequest "CTR-1" (fromGregorian 2027 2 28) 300000 reduced PayOnNextDue "余裕"
        reading ["prepay", "CTR-1", "--keep-payment"] options
            `shouldBe` Just (RecordPrepaymentAction (request Nothing))
        reading ["prepay", "CTR-1"] (options <> [("--reduce-payment-to", "150000")])
            `shouldBe` Just (RecordPrepaymentAction (request (Just 150000)))
        reading ["prepay", "CTR-1"] options `shouldBe` Nothing
        reading ["prepay", "CTR-1", "--keep-payment"] (options <> [("--reduce-payment-to", "150000")])
            `shouldBe` Nothing
        reading ["prepay", "CTR-1", "--keep-payment"] (filter ((/= "--pay-interest") . fst) options)
            `shouldBe` Nothing
    it "UX-010 marks a dry run, given once" $ do
        let
            tried options =
                fmap (fst . snd)
                    <$> loanCommand
                        ( [ "prepay"
                          , "CTR-1"
                          , "--keep-payment"
                          , "--on"
                          , "2027-02-28"
                          , "--amount"
                          , "1"
                          , "--pay-interest"
                          , "now"
                          , "--reason"
                          , "r"
                          ]
                            <> options
                        )
        tried [] `shouldBe` Just (Just Record)
        tried ["--dry-run"] `shouldBe` Just (Just DryRun)
        tried ["--dry-run", "--dry-run"] `shouldBe` Just Nothing
