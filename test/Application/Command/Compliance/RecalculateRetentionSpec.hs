-- | 保存期間の再計算（FR-RET-003）。
module Application.Command.Compliance.RecalculateRetentionSpec (spec) where

import Test.Hspec

import Application.Command.Compliance.RecalculateRetention
import Application.Port.Compliance.RecalculateRetention
import Application.Port.Resolve.Error (RequestError (..))
import Application.Port.Resolve.Reference
import Domain.Book
import Support.AppFixtures
import Support.History

import Domain.Preservation qualified as P


spec :: Spec
spec = describe "recalculateRetention" $ do
    it "FR-RET-003 refuses to record a recalculation that changes nothing" $ do
        (state, o) <- withObligation
        recalculateRetention
            (historyEnv 5000)
            state
            ( RecalculateRetentionRequest
                (displayObligationIn (bookPreservation state) (P.obligationId o))
                "確認のため"
            )
            `shouldSatisfy` isRejected
    it "requires a reason and a known obligation" $ do
        s <- bookCreated
        requestErrors (recalculateRetention (envOn 4) s (RecalculateRetentionRequest "OBL-00000000" " "))
            `shouldBe` [UnknownReference "OBL-00000000", EmptyReason "理由"]
