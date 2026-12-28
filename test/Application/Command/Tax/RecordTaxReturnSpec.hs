-- | 提出した申告の記録（FR-AMD-001・002・004、設計書 6.30）。
module Application.Command.Tax.RecordTaxReturnSpec (spec) where

import Test.Hspec

import Data.Text qualified as T

import Application.Command.Env
import Application.Command.Error (AppError (Rejected))
import Application.Command.Reporting.FinalizeReport (finalizeReport)
import Application.Command.Tax.RecordTaxReturn
import Application.Command.Tax.WithdrawTaxReturn (withdrawTaxReturn)
import Application.Port.Reporting.FinalizeReport
import Application.Port.Resolve.Error (RequestError (..))
import Application.Port.Resolve.Reference (resolveReport, resolveTaxReturn)
import Application.Port.Tax.RecordTaxReturn
import Application.Port.Tax.WithdrawTaxReturn (WithdrawTaxReturnRequest (..))
import Domain.Book
import Domain.Reporting.Statement
import Domain.TaxReturn
import Domain.Taxpayer (taxPeriodText)
import Interface.Catalog.Language (Language (..))
import Interface.Presenter.Tax.Return (presentTaxReturns)
import Query.TaxReturnView
import Support.AppFixtures
import Support.Fixtures (expectJust)


incomeTax :: RecordTaxReturnRequest
incomeTax = RecordTaxReturnRequest "TP2027" IncomeTax (read "2028-03-10") Nothing Nothing


amending :: Bool -> RecordTaxReturnRequest
amending byAuthority =
    incomeTax {
        rrFiledOn = read "2028-05-01"
        , rrAmends = Just (AmendsRequest "RTN-ffffffff" byAuthority "経費の計上漏れ")
        }


-- | 元の申告を指す。
of' :: RecordTaxReturnRequest -> Committed RecordTaxReturnResponse -> RecordTaxReturnRequest
of' request original =
    request {
        rrAmends =
            (\a -> a {amOriginal = responseTaxReturn (committedResponse original)}) <$> rrAmends request
        }


recorded :: Committed RecordTaxReturnResponse -> IO TaxReturn
recorded c = do
    let
        returns = bookTaxReturns (committedState c)
    i <- expectResolved (resolveTaxReturn returns (responseTaxReturn (committedResponse c)))
    expectJust "the return" (findTaxReturn i returns)


refused :: Either AppError a -> [TaxReturnError]
refused = \case
    Left (Rejected es) -> [e | BookTaxReturnError e <- es]
    _ -> []


spec :: Spec
spec = describe "recordTaxReturn" $ do
    it "AC-125 FR-AMD-004 records the tax, the period, the day and the report it was based on" $ do
        s <- taxpayerRecorded
        frozen <-
            expectCommitted
                ( finalizeReport
                    (envOn 20)
                    s
                    (FinalizeReportRequest TrialBalance (AsOf (read "2027-12-31")) PostedOnly Nothing [] Nothing)
                )
        let
            frozenId = responseReport (committedResponse frozen)
        based <- expectResolved (resolveReport (bookReports (committedState frozen)) frozenId)
        c <-
            expectCommitted
                (recordTaxReturn (envOn 21) (committedState frozen) incomeTax {rrReport = Just frozenId})
        input <- taxReturnInputOf <$> recorded c
        ( returnKind input
            , returnTax input
            , taxPeriodText (returnPeriod input)
            , returnFiledOn input
            , returnReport input
            )
            `shouldBe` (InitialReturn, IncomeTax, "TP2027", read "2028-03-10", Just based)
        presentTaxReturns Japanese (committedState c) (taxReturnViews [] (committedState c))
            `shouldSatisfy` \ls -> all (\w -> any (w `T.isInfixOf`) ls) ["所得税", "TP2027", "2028-03-10", frozenId, "最初の申告"]
    it "FR-AMD-001 FR-AMD-002 keeps the first return and shows which return amended it" $ do
        s <- taxpayerRecorded
        original <- expectCommitted (recordTaxReturn (envOn 20) s incomeTax)
        kept <- recorded original
        amended <-
            expectCommitted
                (recordTaxReturn (envOn 21) (committedState original) (amending False `of'` original))
        later <- recorded amended
        (returnKind (taxReturnInputOf later), returnAmendsOf later, returnReason (taxReturnInputOf later))
            `shouldBe` (AmendedReturn, Just (taxReturnIdOf kept), Just "経費の計上漏れ")
        let
            views = taxReturnViews [] (committedState amended)
        map viewReturn views `shouldBe` [kept, later]
        map viewAmendedBy views `shouldBe` [[taxReturnIdOf later], []]
        corrected <-
            expectCommitted (recordTaxReturn (envOn 22) (committedState amended) (amending True `of'` amended))
        (returnKind . taxReturnInputOf <$> recorded corrected) `shouldReturn` CorrectionByAuthority
    it "WH5 refuses a second first return for the same tax and period, and takes another tax" $ do
        s <- taxpayerRecorded
        c <- expectCommitted (recordTaxReturn (envOn 20) s incomeTax)
        first' <- recorded c
        refused (recordTaxReturn (envOn 21) (committedState c) incomeTax)
            `shouldBe` [InitialReturnExists (taxReturnIdOf first')]
        _ <-
            expectCommitted (recordTaxReturn (envOn 21) (committedState c) incomeTax {rrTax = ConsumptionTax})
        pure ()
    it "WH3 refuses to amend a return of another tax" $ do
        s <- taxpayerRecorded
        c <- expectCommitted (recordTaxReturn (envOn 20) s incomeTax)
        refused
            (recordTaxReturn (envOn 21) (committedState c) (amending False `of'` c) {rrTax = ConsumptionTax})
            `shouldSatisfy` \case [AmendmentTaxMismatch _] -> True; _ -> False
    it "FR-AMD-004 refuses a period that is not recorded for the taxpayer" $ do
        s <- taxpayerRecorded
        refused (recordTaxReturn (envOn 20) s incomeTax {rrPeriod = "TP2031"})
            `shouldSatisfy` \case [ReturnPeriodNotRecorded p] -> taxPeriodText p == "TP2031"; _ -> False
    it "FR-AMD-004 lets a wrong record be withdrawn and recorded again" $ do
        s <- taxpayerRecorded
        wrong <- expectCommitted (recordTaxReturn (envOn 20) s incomeTax {rrFiledOn = read "2028-03-01"})
        let
            request = WithdrawTaxReturnRequest (responseTaxReturn (committedResponse wrong)) "提出日の誤り"
        gone <- expectCommitted (withdrawTaxReturn (envOn 21) (committedState wrong) request)
        refused (recordTaxReturn (envOn 22) (committedState gone) (amending False `of'` wrong))
            `shouldSatisfy` \case [ReturnAlreadyWithdrawn _] -> True; _ -> False
        right <- expectCommitted (recordTaxReturn (envOn 22) (committedState gone) incomeTax)
        map (returnFiledOn . taxReturnInputOf) (standingReturns (bookTaxReturns (committedState right)))
            `shouldBe` [read "2028-03-10"]
        length (findAllTaxReturns (bookTaxReturns (committedState right))) `shouldBe` 2
    it "reports an unreadable period, an unknown report and an unknown original at once" $ do
        s <- bookCreated
        requestErrors
            (recordTaxReturn (envOn 2) s (amending False) {rrPeriod = " ", rrReport = Just "RPT-ffffffff"})
            `shouldBe` [MalformedReference " ", UnknownReference "RPT-ffffffff", UnknownReference "RTN-ffffffff"]
