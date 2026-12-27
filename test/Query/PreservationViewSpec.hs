-- | 法定保存の状況の一覧（FR-PRS-005, FR-RET-001）。
module Query.PreservationViewSpec (spec) where

import Data.Time.Calendar (fromGregorian)
import Test.Hspec

import Application.Command.Env (Committed (..), freshId)
import Application.Command.Evidence.RegisterEvidence (registerEvidence)
import Application.Command.Evidence.WithdrawEvidence (withdrawEvidence)
import Application.Port.Evidence.WithdrawEvidence (WithdrawEvidenceRequest (..))
import Application.Port.Resolve.Reference (displayEvidenceIn)
import Domain.Book (bookEvidence)
import Query.PreservationView
import Support.AppFixtures
import Support.Fixtures (checkedNow)
import Support.History

import Domain.Preservation qualified as P


spec :: Spec
spec = describe "法定保存の一覧" $ do
    it "FR-PRS-005 shows an unassessed evidence as not settled, and drops a withdrawn one" $ do
        s <- bookCreated
        c <- expectCommitted (registerEvidence (envOn 4) s (evidenceRequest 'b'))
        let
            state = committedState c
            evidence = freshId 1 (envOn 4)
        row <- firstOf (preservationRows checkedNow state)
        (rowEvidence row, rowLatest row, isSettled row) `shouldBe` (evidence, Nothing, False)
        withdrawn <-
            expectCommitted
                ( withdrawEvidence
                    (envOn 5)
                    state
                    (WithdrawEvidenceRequest (displayEvidenceIn (bookEvidence state) evidence) "誤登録")
                )
        preservationRows checkedNow (committedState withdrawn) `shouldBe` []
    it "FR-RET-001 keeps an obligation in the list after its period, judged on the given day" $ do
        (state, _) <- withObligation
        let
            expired day = [() | RetentionRow _ (P.Expired _) <- retentionRows day state]
        retentionRows (fromGregorian 2027 3 1) state `shouldNotBe` []
        expired (fromGregorian 2027 3 1) `shouldBe` []
        expired (fromGregorian 2100 1 1) `shouldNotBe` []
