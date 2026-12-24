-- | 保存義務の終了（FR-RET-004）。
module Application.Command.Compliance.ReleaseObligationSpec (spec) where

import Data.Time.Calendar (fromGregorian)
import Test.Hspec

import Application.Command.Compliance.ReleaseObligation
import Application.Command.Env
import Application.Port.Compliance.ReleaseObligation
import Application.Port.Resolve.Error (RequestError (..))
import Application.Port.Resolve.Reference
import Domain.Book
import Support.AppFixtures
import Support.History

import Domain.Preservation qualified as P


spec :: Spec
spec = describe "releaseObligation" $ do
    it "FR-RET-004 ends the obligation only after its period, judged by the book's date" $ do
        (state, o) <- withObligation
        let
            request =
                ReleaseObligationRequest
                    (displayObligationIn (bookPreservation state) (P.obligationId o))
                    "保存期間が過ぎた"
            env = historyEnv 5000
        releaseObligation env state request `shouldSatisfy` isRejected
        c <-
            expectCommitted (releaseObligation env {envRecordedAt = at (fromGregorian 2100 1 1)} state request)
        resolveObligation (bookPreservation (committedState c)) (responseReleased (committedResponse c))
            `shouldBe` Right (P.obligationId o)
    it "requires a reason" $ do
        s <- bookCreated
        requestErrors (releaseObligation (envOn 4) s (ReleaseObligationRequest "OBL-00000000" ""))
            `shouldBe` [UnknownReference "OBL-00000000", EmptyReason "理由"]
