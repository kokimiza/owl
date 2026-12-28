-- | 締めの再開（FR-CLS-018）。
module Application.Command.Closing.ReopenCloseSpec (spec) where

import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty (..))
import Test.Hspec

import Data.Text qualified as T

import Application.Command.Closing.ClosePeriod (closePeriod)
import Application.Command.Closing.ReopenClose
import Application.Command.Env
import Application.Command.Error (AppError (Rejected))
import Application.Command.Period.AddFiscalYear (addFiscalYear)
import Application.Command.Run (commitCommands)
import Application.Command.Tax.RecordTaxReturn (recordTaxReturn)
import Application.Command.Tax.WithdrawTaxReturn (withdrawTaxReturn)
import Application.Port.Closing.ClosePeriod (ClosePeriodRequest (..), ClosePeriodResponse (..))
import Application.Port.Closing.ReopenClose
import Application.Port.Period.AddFiscalYear (AddFiscalYearRequest (..))
import Application.Port.Resolve.Error (RequestError (..))
import Application.Port.Resolve.Reference
import Application.Port.Tax.RecordTaxReturn
    ( RecordTaxReturnRequest (..)
    , RecordTaxReturnResponse (..)
    )
import Application.Port.Tax.WithdrawTaxReturn (WithdrawTaxReturnRequest (..))
import Domain.Book
import Domain.TaxReturn (FiledTax (IncomeTax), returnFiledOn, taxReturnInputOf)
import Domain.Taxpayer (TaxpayerCommand (RecordPeriodProfile))
import Infrastructure.OpenBook (Failure (Refused))
import Interface.Catalog.Language (Language (English))
import Interface.Presenter.Failure (labelsFor, presentFailure)
import Support.AppFixtures
import Support.TaxpayerFixtures (individualProfile)

import Domain.Closing qualified as Closing


-- | 1 月から n 月までを順に締めた帳簿と、各月の締めの正式な ID。
monthsClosed :: Int -> IO (BookState, [Closing.CloseId])
monthsClosed n = monthsClosedIn n =<< bookCreated


monthsClosedIn :: Int -> BookState -> IO (BookState, [Closing.CloseId])
monthsClosedIn n = go (1 :: Int) []
    where
        go m ids s
            | m > n = pure (s, reverse ids)
            | otherwise = do
                c <-
                    closedWithAcks
                        ( \acks ->
                            closePeriod (envOn (fromIntegral (10 + m))) s (ClosePeriodRequest (month m) acks emptyCheckInputs)
                        )
                i <-
                    expectResolved
                        (resolveClose (bookClosings (committedState c)) (responseClose (committedResponse c)))
                go (m + 1) (i : ids) (committedState c)
        month m = "2027-" <> (if m < 10 then "0" else "") <> T.show m


spec :: Spec
spec = describe "reopenClose" $ do
    it "FR-CLS-018 reopens the latest close with the reason and keeps its reports" $ do
        (s, ids) <- monthsClosed 2
        case ids of
            [_, february] -> do
                c <-
                    expectCommitted
                        ( reopenClose
                            (envOn 30)
                            s
                            (ReopenCloseRequest (displayCloseIn (bookClosings s) february) "2 月の仕訳漏れ" False)
                        )
                let
                    reopened = Closing.findClose february (bookClosings (committedState c))
                (Closing.closeStatus <$> reopened) `shouldSatisfy` \case Just (Closing.Reopened _) -> True; _ -> False
                (length . Closing.closeReports <$> reopened) `shouldBe` Just 3
            _ -> expectationFailure "expected two closes"
    it "FR-CLS-018 rejects reopening a month before a later closed month through the domain" $ do
        (s, ids) <- monthsClosed 2
        january <- firstOf ids
        reopenClose (envOn 30) s (ReopenCloseRequest (displayCloseIn (bookClosings s) january) "訂正" False)
            `shouldSatisfy` isRejected
    it "reports an unknown close and an empty reason at once" $ do
        s <- bookCreated
        requestErrors (reopenClose (envOn 2) s (ReopenCloseRequest "CLS-00000000" "" False))
            `shouldBe` [UnknownReference "CLS-00000000", EmptyReason "reason"]
    describe "申告済みの期間" $ do
        it "AC-125 FR-AMD-004 says that the period was filed, and reopens it once that is known" $ do
            (s, january, _) <- filed
            let
                request = ReopenCloseRequest (displayCloseIn (bookClosings s) january) "経費の計上漏れ"
            case reopenClose (envOn 41) s (request False) of
                Left (Rejected [ReopensFiledPeriod returns]) ->
                    map (returnFiledOn . taxReturnInputOf) (toList returns) `shouldBe` [read "2028-03-10"]
                other -> expectationFailure (either show (const "reopened without a warning") other)
            c <- expectCommitted (reopenClose (envOn 41) s (request True))
            (Closing.closeStatus <$> Closing.findClose january (bookClosings (committedState c)))
                `shouldSatisfy` \case Just (Closing.Reopened _) -> True; _ -> False
        it "AC-125 FR-AMD-004 still needs a reason" $ do
            (s, january, _) <- filed
            requestErrors
                (reopenClose (envOn 41) s (ReopenCloseRequest (displayCloseIn (bookClosings s) january) " " True))
                `shouldBe` [EmptyReason "reason"]
        it "FR-AMD-004 warns no more once the record of the return is withdrawn" $ do
            (s, january, recorded) <- filed
            c <- expectCommitted (withdrawTaxReturn (envOn 41) s (WithdrawTaxReturnRequest recorded "期間の誤り"))
            let
                later = committedState c
            _ <-
                expectCommitted
                    ( reopenClose
                        (envOn 42)
                        later
                        (ReopenCloseRequest (displayCloseIn (bookClosings later) january) "訂正" False)
                    )
            pure ()
        it "FR-AMD-004 does not warn when no return was filed for the period" $ do
            (s, ids) <- monthsClosedIn 1 =<< taxpayerRecorded
            january <- firstOf ids
            _ <-
                expectCommitted
                    (reopenClose (envOn 41) s (ReopenCloseRequest (displayCloseIn (bookClosings s) january) "訂正" False))
            pure ()
        it "FR-AMD-004 does not warn for a return of another period" $ do
            opened <- taxpayerRecorded
            next <-
                expectCommitted
                    (addFiscalYear (envOn 5) opened (AddFiscalYearRequest (read "2028-01-01") (read "2028-12-31")))
            profile <- individualProfile 2028
            known <-
                expectCommitted
                    (commitCommands (envOn 6) (committedState next) (WriteTaxpayer (RecordPeriodProfile profile) :| []))
            (s, ids) <- monthsClosedIn 1 (committedState known)
            january <- firstOf ids
            c <- expectCommitted (recordTaxReturn (envOn 40) s incomeTax {rrPeriod = "TP2028"})
            let
                later = committedState c
            _ <-
                expectCommitted
                    ( reopenClose
                        (envOn 41)
                        later
                        (ReopenCloseRequest (displayCloseIn (bookClosings later) january) "訂正" False)
                    )
            pure ()
        it "UX-012 the refusal names the return and says how to go on" $ do
            (s, january, _) <- filed
            case reopenClose (envOn 41) s (ReopenCloseRequest (displayCloseIn (bookClosings s) january) "訂正" False) of
                Left failure ->
                    presentFailure English (labelsFor s) (Refused failure)
                        `shouldSatisfy` \notice ->
                            all
                                (`mentions` notice)
                                ["E-CLS-006", "Income tax TP2027 2028-03-10", "--already-filed", "owl tax return"]
                Right _ -> expectationFailure "reopened without a warning"
        it "FR-AMD-004 tells first why a close cannot be reopened at all" $ do
            (s, ids) <- monthsClosedIn 2 =<< taxpayerRecorded
            january <- firstOf ids
            c <- expectCommitted (recordTaxReturn (envOn 40) s incomeTax)
            let
                later = committedState c
            reopenClose
                (envOn 41)
                later
                (ReopenCloseRequest (displayCloseIn (bookClosings later) january) "訂正" False)
                `shouldSatisfy` \case Left (Rejected [BookClosingError _]) -> True; _ -> False
    where
        incomeTax = RecordTaxReturnRequest "TP2027" IncomeTax (read "2028-03-10") Nothing Nothing
        -- 1 月を締め、2027 年の所得税を申告した帳簿
        filed = do
            (s, ids) <- monthsClosedIn 1 =<< taxpayerRecorded
            january <- firstOf ids
            c <- expectCommitted (recordTaxReturn (envOn 40) s incomeTax)
            pure (committedState c, january, responseTaxReturn (committedResponse c))
