-- | 税務判定の再評価（FR-TAX-014、設計書 6.16.4）。
module Application.Command.Tax.ReassessTaxSpec (spec) where

import Test.Hspec

import Application.Command.Env
import Application.Command.Tax.ReassessTax
import Application.Port.Resolve.Error (RequestError (..))
import Application.Port.Resolve.Reference (displayTaxAssessmentIn, resolveTaxAssessment)
import Application.Port.Tax.AssessTax (TaxContentRequest (..))
import Application.Port.Tax.ReassessTax
import Domain.Book
import Domain.LegalRule (ruleIdText)
import Domain.Shared.Reason (reasonToText)
import Domain.Tax
import Support.AppFixtures
import Support.Fixtures (expectJust)
import Support.History


spec :: Spec
spec = describe "reassessTax" $ do
    it "FR-TAX-014 keeps the earlier assessment as it was, and inherits its subject and period" $ do
        (state, earlier, request) <- prepared
        c <- expectCommitted (reassessTax (historyEnv 5000) state request)
        let
            tax = bookTax (committedState c)
            response = committedResponse c
        new <-
            expectResolved (resolveTaxAssessment tax (responseTaxReassessment response))
                >>= expectJust "the new assessment"
                    . (`findTaxAssessment` tax)
        old <- expectJust "the earlier assessment" (findTaxAssessment (taxAssessmentId earlier) tax)
        taxAssessmentInput old `shouldBe` taxAssessmentInput earlier
        taxAssessmentBasis old `shouldBe` taxAssessmentBasis earlier
        taxAssessmentRules old `shouldBe` taxAssessmentRules earlier
        case taxAssessmentStatus old of
            Superseded by why -> (by, reasonToText why) `shouldBe` (taxAssessmentId new, "輸出免税だった")
            CurrentAssessment -> expectationFailure "still current"
        taxAssessmentStatus new `shouldBe` CurrentAssessment
        taxCategory (taxAssessmentInput earlier) `shouldNotBe` ExportExempt
        taxCategory (taxAssessmentInput new) `shouldBe` ExportExempt
        taxSubject (taxAssessmentInput new) `shouldBe` taxSubject (taxAssessmentInput earlier)
        taxPeriod (taxAssessmentInput new) `shouldBe` taxPeriod (taxAssessmentInput earlier)
        responseReplacedTaxAssessment response
            `shouldBe` displayTaxAssessmentIn tax (taxAssessmentId earlier)
        -- 置き換え済みの判定は再評価できない
        reassessTax (historyEnv 5001) (committedState c) request `shouldSatisfy` isRejected
    it "FR-TAX-014 requires a reason and an assessment that exists" $ do
        (state, _, request) <- prepared
        requestErrors
            (reassessTax (historyEnv 5000) state request {rtPrevious = "TAX-ffffffff", rtReason = " "})
            `shouldBe` [UnknownReference "TAX-ffffffff", EmptyReason "理由"]
    where
        prepared = do
            state <- historyState <$> richHistory
            earlier <-
                firstOf [a | a <- allTaxAssessments (bookTax state), taxAssessmentStatus a == CurrentAssessment]
            pure
                ( state
                , earlier
                , ReassessTaxRequest
                    (displayTaxAssessmentIn (bookTax state) (taxAssessmentId earlier))
                    ( TaxContentRequest
                        ExportExempt
                        (ruleIdText (taxRule (taxAssessmentInput earlier)))
                        Nothing
                        Nothing
                        Nothing
                        []
                        []
                    )
                    "輸出免税だった"
                )
