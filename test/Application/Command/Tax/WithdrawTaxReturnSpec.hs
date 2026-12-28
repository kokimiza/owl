-- | 誤って記録した申告の取下げ（FR-AMD-004、設計書 6.30.2）。
module Application.Command.Tax.WithdrawTaxReturnSpec (spec) where

import Test.Hspec

import Data.Text qualified as T

import Application.Command.Env
import Application.Command.Error (AppError (Rejected))
import Application.Command.Tax.RecordTaxReturn (recordTaxReturn)
import Application.Command.Tax.WithdrawTaxReturn
import Application.Port.Resolve.Error (RequestError (..))
import Application.Port.Resolve.Reference (displayTaxReturnIn)
import Application.Port.Tax.RecordTaxReturn
import Application.Port.Tax.WithdrawTaxReturn
import Domain.Book
import Domain.Shared.Reason (reasonToText)
import Domain.TaxReturn
import Interface.Catalog.Language (Language (..))
import Interface.Presenter.Tax.Return (presentTaxReturns)
import Query.TaxReturnView (taxReturnViews)
import Support.AppFixtures


spec :: Spec
spec = describe "withdrawTaxReturn" $ do
    it "FR-AMD-004 keeps the withdrawn record with its reason" $ do
        (s, first') <- twoReturns
        let
            only = committedState first'
        c <- expectCommitted (withdrawTaxReturn (envOn 30) only (request first'))
        case findAllTaxReturns (bookTaxReturns (committedState c)) of
            [r] -> case returnStatusOf r of
                WithdrawnReturn why -> reasonToText why `shouldBe` "提出日の誤り"
                StandingReturn -> expectationFailure "still standing"
            other -> expectationFailure (show other)
        presentTaxReturns Japanese (committedState c) (taxReturnViews [] (committedState c))
            `shouldSatisfy` any ("取り下げた記録（提出日の誤り）" `T.isInfixOf`)
        length (findAllTaxReturns (bookTaxReturns s)) `shouldBe` 2
    it "FR-AMD-004 refuses to withdraw a record twice" $ do
        (_, first') <- twoReturns
        c <- expectCommitted (withdrawTaxReturn (envOn 30) (committedState first') (request first'))
        withdrawTaxReturn (envOn 31) (committedState c) (request first')
            `shouldSatisfy` \case Left (Rejected [BookTaxReturnError (ReturnAlreadyWithdrawn _)]) -> True; _ -> False
    it "WH3 refuses to withdraw a return that another return amends, until that one is withdrawn" $ do
        (s, _) <- twoReturns
        [original, amending] <- pure (map (shownIn s) (findAllTaxReturns (bookTaxReturns s)))
        withdrawTaxReturn (envOn 30) s original
            `shouldSatisfy` \case Left (Rejected [BookTaxReturnError (ReturnHasAmendment _)]) -> True; _ -> False
        c <- expectCommitted (withdrawTaxReturn (envOn 30) s amending)
        _ <- expectCommitted (withdrawTaxReturn (envOn 31) (committedState c) original)
        pure ()
    it "reports an unknown return and an empty reason at once" $ do
        s <- bookCreated
        requestErrors (withdrawTaxReturn (envOn 2) s (WithdrawTaxReturnRequest "RTN-ffffffff" " "))
            `shouldBe` [UnknownReference "RTN-ffffffff", EmptyReason "reason"]
    where
        request c = WithdrawTaxReturnRequest (responseTaxReturn (committedResponse c)) "提出日の誤り"
        shownIn s r = WithdrawTaxReturnRequest (displayTaxReturnIn (bookTaxReturns s) (taxReturnIdOf r)) "提出日の誤り"
        -- 最初の申告だけの帳簿と、それを訂正した申告もある帳簿
        twoReturns = do
            s <- taxpayerRecorded
            first' <-
                expectCommitted
                    ( recordTaxReturn
                        (envOn 20)
                        s
                        (RecordTaxReturnRequest "TP2027" IncomeTax (read "2028-03-10") Nothing Nothing)
                    )
            second <-
                expectCommitted
                    ( recordTaxReturn
                        (envOn 21)
                        (committedState first')
                        ( RecordTaxReturnRequest
                            "TP2027"
                            IncomeTax
                            (read "2028-05-01")
                            Nothing
                            (Just (AmendsRequest (responseTaxReturn (committedResponse first')) False "計上漏れ"))
                        )
                    )
            pure (committedState second, first')
