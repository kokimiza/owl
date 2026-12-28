-- | コントローラー：取引情報と仕訳明細表の入力欄からリクエストへの詰め替え（要件 7.1）。
module Interface.Controller.Transaction.RecordTransactionSpec (spec) where

import Data.Containers.ListUtils (nubOrd)
import Data.Either (isLeft)
import Data.Foldable (for_, toList)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Time.Calendar (Day, fromGregorian)
import Test.Hspec

import Data.List.NonEmpty qualified as NE

import Application.Port.Resolve.Input (AxisRequest (..), TagRequest (..))
import Application.Port.Transaction.RecordTransaction
import Domain.Book.Account (Side (..))
import Domain.Fact (FactKind (..))
import Domain.Management.Tags (TaxTreatment (..))
import Domain.Policy (Treatment (..))
import Domain.Tax.LineRateService (LineTaxInput (..))
import Interface.Catalog.Token (factKindTokens, treatmentTokens)
import Interface.Controller.Form (FieldError (..), FieldProblem (..))
import Interface.Controller.Transaction.RecordTransaction
import Support.AppFixtures


today :: Day
today = fromGregorian 2027 3 1


spec :: Spec
spec = describe "transactionRequest" $ do
    it "7.1 fills the request from the form" $
        transactionRequest (filled (transactionFields today) purchaseTyped) `shouldBe` Right purchase
    it "starts on today as a draft expense in Japanese business words" $
        map (`lookup` transactionFields today) [KindField, DateField, TreatmentField, PostField]
            `shouldBe` [Just "仕入", Just "2027-03-01", Just "費用計上", Just "いいえ"]
    it "leaves blank optional fields out and keeps a draft when not posting" $
        transactionRequest
            ( filled
                (transactionFields today)
                (purchaseTyped <> [(CounterpartyField, "  "), (ReasonField, ""), (PostField, "いいえ")])
            )
            `shouldBe` Right purchase {rtCounterparty = Nothing, rtReason = Nothing, rtPost = False}
    it "parses multiple lines with sub-account, department, tax, due date, counterparty and memo" $
        rtLines
            <$> transactionRequest
                ( filled
                    (transactionFields today)
                    ( purchaseTyped
                        <> [
                               ( LinesField
                               , "借方|5110|11,000|01|D1|標準税率|税込||2027-03-31|文具店|消耗品; 貸方|2012|11,000"
                               )
                           ]
                    )
                )
            `shouldBe` Right
                ( TransactionLineRequest
                    "5110"
                    (Just "01")
                    Debit
                    11000
                    (Just "文具店")
                    (Just "D1")
                    (Just (LineTaxInput StandardRated Nothing (Just True) Nothing))
                    (Just (fromGregorian 2027 3 31))
                    (Just "消耗品")
                    []
                    :| [simpleLine Credit "2012" 11000]
                )
    it "FR-TAX-002 reads a rate written after the category, and refuses one that is not a percentage" $ do
        let
            taxOf treatment =
                either (const Nothing) (fmap (\t -> (inputTreatment t, inputRate t)) . tlTax . NE.head . rtLines) $
                    transactionRequest
                        ( filled
                            (transactionFields today)
                            (purchaseTyped <> [(LinesField, "借方|5110|10,800|||" <> treatment <> "; 貸方|2012|10,800")])
                        )
        taxOf "軽減（飲食料品）" `shouldBe` Just (ReducedFood, Nothing)
        taxOf "軽減（飲食料品）8%" `shouldBe` Just (ReducedFood, Just (8 / 100))
        taxOf "軽減（新聞） 8%" `shouldBe` Just (ReducedNewspaper, Just (8 / 100))
        taxOf "標準税率7.8%" `shouldBe` Just (StandardRated, Just (78 / 1000))
        for_ ["標準税率8", "標準税率%", "標準税率-8%", "標準税率8.%", "標準税率1.2.3%", "課税10%", "軽減", "8%"] \bad ->
            taxOf bad `shouldBe` Nothing
    it
        "FR-MGT-001 reads the assignments of a line from its last column, and refuses one without a value"
        $ do
            let
                tagsOf lines' =
                    fmap (toList . fmap tlTags . rtLines) $
                        transactionRequest (filled (transactionFields today) (purchaseTyped <> [(LinesField, lines')]))
            tagsOf "借方|5110|100|||||||||dept=営業, 製品=A; 貸方|2012|100"
                `shouldBe` Right [[TagRequest DepartmentAxisRequest "営業", TagRequest (DimensionAxisRequest "製品") "A"], []]
            tagsOf "借方|5110|100|||||||||dept=; 貸方|2012|100" `shouldSatisfy` isLeft
            tagsOf "借方|5110|100|||||||||営業; 貸方|2012|100" `shouldSatisfy` isLeft
    it "parses evidence and clearing targets" $
        (\r -> (rtEvidence r, rtClearings r))
            <$> transactionRequest
                ( filled
                    (transactionFields today)
                    ( purchaseTyped
                        <> [ (EvidenceField, "EVD-11111111, EVD-22222222")
                           , (ClearingsField, "2012|JE-12345678/2|1|60,000")
                           ]
                    )
                )
            `shouldBe` Right (["EVD-11111111", "EVD-22222222"], [ClearingTargetRequest "2012" "JE-12345678/2" 1 60000])
    it "leaves the judgement of a zero amount to the domain" $
        rtLines
            <$> transactionRequest
                (filled (transactionFields today) (purchaseTyped <> [(LinesField, "借方|1111|0; 貸方|2012|0")]))
            `shouldBe` Right (simpleLine Debit "1111" 0 :| [simpleLine Credit "2012" 0])
    it "rejects unreadable lines, clearings, dates and choices" $
        transactionRequest
            ( filled
                (transactionFields today)
                ( purchaseTyped
                    <> [ (KindField, "贈与")
                       , (DateField, "2027-02-30")
                       , (LinesField, "左|1111|100")
                       , (ClearingsField, "2012|JE-1")
                       , (TreatmentField, "")
                       , (PostField, "たぶん")
                       ]
                )
            )
            `shouldBe` Left
                [ FieldError KindField (NotOneOf (map fst factKindTokens))
                , FieldError DateField NotADate
                , FieldError LinesField NotTransactionLines
                , FieldError TreatmentField Missing
                , FieldError ClearingsField NotClearingTargets
                , FieldError PostField (NotOneOf ["はい", "いいえ"])
                ]
    it "rejects amounts with decimals or letters" $
        map
            ( \a ->
                transactionRequest
                    (filled (transactionFields today) (purchaseTyped <> [(LinesField, a)]))
            )
            ["借方|1111|1.5; 貸方|2012|1", "借方|1111|100円; 貸方|2012|100"]
            `shouldBe` replicate 2 (Left [FieldError LinesField NotTransactionLines])
    it "names each fact kind and treatment once in Japanese" $ do
        map snd factKindTokens
            `shouldBe` [ Sale
                       , Purchase
                       , Receipt
                       , Payment
                       , ResourceAcquisition
                       , ResourceDisposal
                       , Borrowing
                       , Repayment
                       , Transfer
                       , CapitalContribution
                       , OwnerContribution
                       , OwnerDrawing
                       , Return
                       , Refund
                       ]
        map snd treatmentTokens
            `shouldBe` [ Expense
                       , CapitalizePPE
                       , RecognizePayable
                       , RecognizeReceivable
                       , RecognizeRevenue
                       , SettleOpenItem
                       , TransferFunds
                       , OwnerEquity
                       , Borrow
                       , Repay
                       , NoEntry
                       , Depreciate
                       , Dispose
                       ]
        nubOrd (map fst factKindTokens <> map fst treatmentTokens)
            `shouldBe` map fst factKindTokens <> map fst treatmentTokens
