-- | 証憑不要・取得不能の宣言（FR-EVD-007, FR-TRC-025）。
module Application.Command.Evidence.WaiveEvidenceSpec (spec) where

import Test.Hspec

import Data.Text qualified as T

import Application.Command.Env
import Application.Command.Evidence.WaiveEvidence
import Application.Command.LegalRule.AdoptRuleSet (adoptRuleSet)
import Application.Port.Evidence.WaiveEvidence
import Application.Port.LegalRule.AdoptRuleSet (AdoptRuleSetRequest (..))
import Application.Port.Resolve.Error (RequestError (..))
import Application.Port.Resolve.Reference (resolveFact)
import Domain.Book
import Domain.Evidence
    ( SubjectEvidenceStatus (..)
    , WaiverKind (..)
    , deriveSubjectEvidenceStatus
    )
import Domain.LegalRule (ruleId, ruleIdText, ruleRef, ruleSetRules, ruleVersion, ruleVersionNumber)
import Domain.Shared.Ref (EntityRef (..))
import Support.AppFixtures


spec :: Spec
spec = describe "waiveEvidence" $ do
    it "waives evidence for a fact with a reason, distinguishing 'unobtainable' (FR-TRC-025)" $ do
        sc <- scenario
        w <-
            expectCommitted
                ( waiveEvidence
                    (envOn 4)
                    (scState sc)
                    (WaiveEvidenceRequest (scPurchaseFact sc) (Plain Unobtainable) "紛失・再発行不可")
                )
        fact <- expectResolved (resolveFact (bookFacts (committedState w)) (scPurchaseFact sc))
        deriveSubjectEvidenceStatus (RefFact fact) (bookEvidence (committedState w)) `shouldSatisfy` \case Waived Unobtainable _ -> True; _ -> False
    it "rejects a waiver without a reason" $ do
        sc <- scenario
        requestErrors
            ( waiveEvidence
                (envOn 4)
                (scState sc)
                (WaiveEvidenceRequest (scPurchaseFact sc) (Plain NotRequired) "")
            )
            `shouldBe` [EmptyReason "reason"]
    it "FR-EVD-007 FR-RUL-005 waives evidence by a legal exception the book has adopted" $ do
        sc <- scenario
        adopted <-
            expectCommitted
                (adoptRuleSet (envOn 4) (scState sc) (AdoptRuleSetRequest (ruleSet "test-2027.1" 1 0.2)))
        let
            exception = LegalExceptionApplied (ruleRef (adoptedRule (ruleSet "test-2027.1" 1 0.2)))
            named = nameOf (adoptedRule (ruleSet "test-2027.1" 1 0.2))
        w <-
            expectCommitted
                ( waiveEvidence
                    (envOn 5)
                    (committedState adopted)
                    (WaiveEvidenceRequest (scPurchaseFact sc) (ByLegalException named) "法令上の例外を適用")
                )
        fact <- expectResolved (resolveFact (bookFacts (committedState w)) (scPurchaseFact sc))
        deriveSubjectEvidenceStatus (RefFact fact) (bookEvidence (committedState w))
            `shouldSatisfy` \case Waived kind _ -> kind == exception; _ -> False
    it "FR-RUL-005 rejects a legal exception before the book adopts its rule" $ do
        sc <- scenario
        let
            named = nameOf (adoptedRule (ruleSet "test-2027.1" 1 0.2))
            waive rule =
                requestErrors
                    ( waiveEvidence
                        (envOn 4)
                        (scState sc)
                        (WaiveEvidenceRequest (scPurchaseFact sc) (ByLegalException rule) "法令上の例外を適用")
                    )
        waive named `shouldBe` [UnknownReference named]
        waive "no-version" `shouldBe` [MalformedReference "no-version"]
    where
        adoptedRule set = case ruleSetRules set of
            r : _ -> r
            [] -> error "fixture rule set is empty"
        nameOf rule = ruleIdText (ruleId rule) <> "@" <> T.show (ruleVersionNumber (ruleVersion rule))
