-- | 返済の条件を記録するコマンドの構文（設計書 6.34、DEC-045）。
module Interface.Cli.LoanSpec (spec) where

import Control.Monad (guard)
import Data.Foldable (for_)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (isNothing)
import Data.Time.Calendar (fromGregorian)
import Test.Hspec

import Application.Port.Contract.AccrueInterest
import Application.Port.Contract.AgreeTerms (AgreeTermsRequest (..))
import Application.Port.Contract.AmendTerms (AmendTermsRequest (..))
import Application.Port.Contract.MatchPayment
import Application.Port.Contract.RecordPrepayment (RecordPrepaymentRequest (..))
import Application.Port.Contract.SettlePayment
import Application.Port.Contract.SettlementInput
import Application.Port.Contract.TermsInput
import Application.Port.Contract.UnmatchPayment
import Domain.Contract.Schedule
import Domain.Contract.Settlement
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
    it "FR-SCH-007 drafts the entry for a payment: in full, in part, or itemized with its basis" $ do
        let
            options =
                [ ("--payment", "3")
                , ("--on", "2027-04-30")
                , ("--money", "1012")
                , ("--interest-account", "5201")
                , ("--principal-account", "2021")
                ]
            settled with' extra = reading (["settle", "CTR-1"] <> with') (options <> extra)
            request amount =
                SettlePaymentAction $
                    SettlePaymentRequest
                        "CTR-1"
                        (Installment 3)
                        (fromGregorian 2027 4 30)
                        "1012"
                        [(Interest, "5201"), (Principal, "2021")]
                        amount
                        Nothing
        settled [] [] `shouldBe` Just (request AllOwed)
        settled [] [("--amount", "100000")] `shouldBe` Just (request (PartOwed 100000))
        settled ["--as-contracted"] [("--interest", "5"), ("--principal", "10")]
            `shouldBe` Just (request (Itemized ((Interest, 5) :| [(Principal, 10)]) ContractTerms))
        settled [] [("--principal", "10"), ("--agreed", "元本から")]
            `shouldBe` Just (request (Itemized ((Principal, 10) :| []) (Agreement "元本から")))
        for_
            [ settled [] [("--principal", "10")]
            , settled ["--as-contracted"] []
            , settled ["--as-contracted"] [("--principal", "10"), ("--agreed", "元本から")]
            , settled ["--as-contracted"] [("--principal", "10"), ("--amount", "10")]
            , settled [] [("--amount", "many")]
            ]
            (`shouldBe` Nothing)
    it "FR-SCH-006 matches entries, naming lines and the basis together" $ do
        let
            matching with' extra =
                reading (["match", "CTR-1"] <> with') ([("--payment", "prepay:2"), ("--entry", "JRN-9")] <> extra)
            request parts basis = MatchPaymentAction (MatchPaymentRequest "CTR-1" (PrepaymentLine 2) "JRN-9" parts basis)
        matching [] [] `shouldBe` Just (request [] ContractTerms)
        matching ["--by-law"] [("--interest", "2=1500"), ("--interest", "3=20"), ("--principal", "4=7")]
            `shouldBe` Just (request [(Interest, 2, 1500), (Interest, 3, 20), (Principal, 4, 7)] LegalOrder)
        for_
            [ matching [] [("--interest", "2=1500")]
            , matching ["--by-law"] []
            , matching ["--by-law"] [("--interest", "1500")]
            , matching ["--by-law", "--as-contracted"] [("--interest", "2=1500")]
            ]
            (`shouldBe` Nothing)
        reading ["unmatch", "CTR-1"] [("--payment", "start"), ("--entry", "JRN-9"), ("--reason", "誤り")]
            `shouldBe` Just (UnmatchPaymentAction (UnmatchPaymentRequest "CTR-1" OpeningInterest "JRN-9" "誤り"))
    it "6.34.4 accrues interest through a day" $ do
        let
            options = [("--through", "2027-03-31"), ("--interest-account", "5201"), ("--balance-account", "2013")]
            request reversal =
                AccrueInterestAction
                    (AccrueInterestRequest "CTR-1" (fromGregorian 2027 3 31) "5201" "2013" reversal Nothing)
        reading ["accrue", "CTR-1"] options `shouldBe` Just (request Nothing)
        reading ["accrue", "CTR-1"] (("--reverse-on", "2027-04-01") : options)
            `shouldBe` Just (request (Just (fromGregorian 2027 4 1)))
        reading ["accrue", "CTR-1"] (("--reverse-on", "soon") : options) `shouldBe` Nothing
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
