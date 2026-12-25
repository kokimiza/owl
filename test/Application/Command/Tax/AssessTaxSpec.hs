-- | 税務判定の記録（FR-TAX-001〜003・014、設計書 6.16.1）。
module Application.Command.Tax.AssessTaxSpec (spec) where

import Data.List.NonEmpty (toList)
import Test.Hspec

import Application.Command.Env
import Application.Command.Tax.AssessTax
import Application.Port.Resolve.Error (RequestError (..))
import Application.Port.Resolve.Reference
    ( displayEvidenceIn
    , displayFactIn
    , displayTaxAssessmentIn
    , resolveTaxAssessment
    )
import Application.Port.Tax.AssessTax
import Domain.Book
import Domain.Event (DomainEvent (..))
import Domain.LegalRule (ruleIdText)
import Domain.Shared.Money (Currency (JPY), Money (..))
import Domain.Shared.Ref (EntityRef (..))
import Domain.Tax
import Domain.Taxpayer (taxPeriodText)
import Support.AppFixtures
import Support.History

import Domain.Evidence qualified as Evidence
import Domain.Fact qualified as Fact


spec :: Spec
spec = describe "assessTax" $ do
    it
        "FR-TAX-002 FR-TAX-014 records one tax event with the subject, the evidence and what the user answered"
        $ do
            (state, request, known) <- prepared
            c <- expectCommitted (assessTax (historyEnv 5000) state request)
            let
                saved = committedState c
            i <-
                expectResolved (resolveTaxAssessment (bookTax saved) (responseTaxAssessment (committedResponse c)))
            case toList (committedEvents c) of
                [TaxEvent (TaxAssessed a)] -> do
                    taxAssessmentId a `shouldBe` i
                    taxSubject (taxAssessmentInput a) `shouldBe` taxSubject known
                    taxPeriod (taxAssessmentInput a) `shouldBe` taxPeriod known
                    taxEvidence (taxAssessmentInput a) `shouldBe` taxEvidence known
                    taxableAmount (taxAssessmentInput a) `shouldBe` Just (Money JPY (10 ^ (30 :: Int)))
                    taxAssessmentDeduction a `shouldBe` DeductionNotEvaluated
                other -> expectationFailure (show other)
            responseTaxAssessment (committedResponse c) `shouldBe` displayTaxAssessmentIn (bookTax saved) i
            bookLedger saved `shouldBe` bookLedger state
    it "FR-TAX-003 collects every reference that cannot be read" $ do
        (state, request, _) <- prepared
        requestErrors
            ( assessTax
                (historyEnv 5000)
                state
                request {
                    atSubject = "EVD-1"
                    , atPeriod = ""
                    , atContent = (atContent request) {tcRule = "no.such.rule", tcEvidence = ["EVD-ffffffff"]}
                    }
            )
            `shouldBe` [ UnknownReference "no.such.rule"
                       , UnknownReference "EVD-ffffffff"
                       , WrongReferenceKind "EVD-1"
                       , MalformedReference ""
                       ]
    where
        prepared = do
            state <- historyState <$> richHistory
            known <- taxAssessmentInput <$> firstOf (allTaxAssessments (bookTax state))
            fact <- firstOf (Fact.allFacts (bookFacts state))
            evidence <- firstOf (Evidence.findAllEvidence (bookEvidence state))
            let
                request =
                    AssessTaxRequest
                        (factText state fact)
                        (taxPeriodText (taxPeriod known))
                        ( TaxContentRequest
                            Taxable
                            (ruleIdText (taxRule known))
                            (Just (1 / 10))
                            (Just (10 ^ (30 :: Int)))
                            Nothing
                            [displayEvidenceIn (bookEvidence state) (Evidence.evidenceId evidence)]
                            []
                        )
            pure
                ( state
                , request
                , known {taxSubject = RefFact (Fact.factId fact), taxEvidence = [Evidence.evidenceId evidence]}
                )
        factText state fact = displayFactIn (bookFacts state) (Fact.factId fact)
