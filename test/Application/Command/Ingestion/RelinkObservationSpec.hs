-- | 観測情報の対応付けの訂正（FR-COR-001, FR-MAT-005）。
module Application.Command.Ingestion.RelinkObservationSpec (spec) where

import Test.Hspec

import Application.Command.Env
import Application.Command.Ingestion.IdentifyObservation (identifyObservation)
import Application.Command.Ingestion.RelinkObservation
import Application.Port.Ingestion.IdentifyObservation (IdentifyObservationRequest (..))
import Application.Port.Ingestion.RelinkObservation
import Application.Port.Resolve.Error (RequestError (..))
import Application.Port.Resolve.Reference
import Domain.Book
import Support.AppFixtures

import Domain.Fact qualified as Fact
import Domain.Ingestion qualified as Ingestion


spec :: Spec
spec = describe "relinkObservation" $ do
    it "FR-MAT-005 moves the observation to another fact in one transaction, keeping both steps" $ do
        (s, observations, first) <- withFact
        original <- expectResolved (resolveFact (bookFacts s) first)
        ref <- firstOf observations
        (state, second) <- recordedFact 5 Fact.AsConfirmed s
        identified <-
            expectCommitted
                ( identifyObservation
                    (envOn 6)
                    state
                    (IdentifyObservationRequest ref (displayFactIn (bookFacts state) original) "一致")
                )
        let
            linked = committedState identified
        c <-
            expectCommitted
                ( relinkObservation
                    (envOn 7)
                    linked
                    (RelinkObservationRequest ref (displayFactIn (bookFacts linked) second) "取り違え")
                )
        length (committedEvents c) `shouldBe` 2
        observation <- expectResolved (resolveObservation (bookIngestion (committedState c)) ref)
        ( Ingestion.observationResolution
                <$> Ingestion.findObservation observation (bookIngestion (committedState c))
            )
            `shouldSatisfy` \case
                Just (Ingestion.Identified f _ _) -> f == second
                _ -> False
    it "rejects an observation that is not linked yet" $ do
        (s, observations, fact) <- withFact
        ref <- firstOf observations
        relinkObservation (envOn 6) s (RelinkObservationRequest ref fact "取り違え") `shouldSatisfy` isRejected
    it "requires a reason" $ do
        (s, observations, fact) <- withFact
        ref <- firstOf observations
        requestErrors (relinkObservation (envOn 6) s (RelinkObservationRequest ref fact ""))
            `shouldBe` [EmptyReason "reason"]
