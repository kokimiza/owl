-- | 電子取引データの検索と運用の申告（FR-ETX-003, FR-ETX-004）。
module Application.Command.Compliance.DeclarePracticeSpec (spec) where

import Data.List.NonEmpty (NonEmpty (..))
import Test.Hspec

import Data.Map.Strict qualified as Map

import Application.Command.Compliance.DeclarePractice
import Application.Command.Env
import Application.Port.Compliance.DeclarePractice
import Application.Port.Resolve.Error (RequestError (..))
import Domain.Book
import Domain.Event (DomainEvent (..))
import Domain.LegalRule (Condition (..))
import Domain.Taxpayer (taxPeriodText)
import Support.AppFixtures
import Support.History

import Domain.Preservation qualified as P


spec :: Spec
spec = describe "declarePractice" $ do
    it "FR-ETX-004 records the arrangement and only the answers given" $ do
        state <- historyState <$> richHistory
        obligation <- firstOf (P.allObligations (bookPreservation state))
        let
            period = P.obligationPeriod obligation
            answers = [("etx.readable-display", True), ("etx.download-on-request", False)]
        c <-
            expectCommitted
                ( declarePractice
                    (historyEnv 5000)
                    state
                    (DeclarePracticeRequest (taxPeriodText period) P.OrganizedPaperOutput answers)
                )
        responseDeclaredPeriod (committedResponse c) `shouldBe` taxPeriodText period
        committedEvents c
            `shouldBe` ( PreservationEvent
                            ( P.PracticeDeclared
                                period
                                (P.PracticeDeclaration P.OrganizedPaperOutput (Map.mapKeys Condition (Map.fromList answers)))
                            )
                            :| []
                       )
    it "rejects a period that cannot be read" $ do
        s <- bookCreated
        requestErrors (declarePractice (envOn 4) s (DeclarePracticeRequest "" P.OrganizedPaperOutput []))
            `shouldBe` [MalformedReference ""]
