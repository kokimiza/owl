-- | 確定した報告書の寄与明細を、履歴から計算し直すこと（設計書 6.12.5）。
module Query.ReportBreakdownsSpec (spec) where

import Data.Foldable (for_)
import Data.Time.Calendar (fromGregorian)
import Data.Word (Word64)
import Test.Hspec

import Data.Set qualified as Set

import Application.Command.Env (CommandEnv, Committed (..))
import Application.Command.Error (AppError)
import Application.Command.Reporting.FinalizeReport (finalizeReport)
import Application.Command.Transaction.RecordTransaction (recordTransaction)
import Application.Port.Reporting.FinalizeReport
import Application.Port.Transaction.RecordTransaction (RecordTransactionRequest (..))
import Domain.Book hiding (createBook)
import Domain.Book.Merge (Merged (..))
import Domain.Book.Merge.Fixture
import Domain.Event (DomainEvent (..))
import Domain.Reporting
import Domain.Shared.Id (LineId (..))
import Domain.Shared.Money (minor)
import Query.ReportBreakdowns
import Query.Traceability.Fixture (reportedHistory)
import Support.AppFixtures (payment, purchase)
import Support.Fixtures (expectJust)
import Support.History (History (..), closingHistory, richHistory)

import Domain.Ledger.Journal qualified as Journal


spec :: Spec
spec = describe "FR-RPT-017 FR-TRC-021 6.12.5 報告書の寄与明細の計算し直し" do
    it "finds the lines behind every figure of every finalized report, which add up to the figure" do
        histories <- sequenceA [richHistory, closingHistory, reportedHistory]
        for_ histories \h -> do
            let
                breakdowns = reportBreakdowns (baseTxs h)
                reports = allReports (bookReports (historyState h))
            reports `shouldNotBe` []
            for_ reports \r -> do
                found <- expectJust "the breakdown" (findBreakdown breakdowns (finalizedId r))
                for_ (statementFigures (finalizedStatement r)) \f ->
                    sum (map (minor . snd) (allContributions found f)) + effectsOf f `shouldBe` minor (figureAmount f)
    it "leaves out what a branch recorded beside the report, whichever branch comes first" $
        for_ [(400, 500), (500, 400)] \(beside, reporting) -> do
            (h, other, own, final) <- branched beside reporting
            merged <- either (fail . show) pure (mergeAt (fst final) (baseTxs h <> [other, own, final]))
            let
                history = baseTxs h <> [other, own, final, (mergedTx merged, [])]
            entriesIn history (snd final) `shouldReturn` (postedBy (baseTxs h) <> postedBy [own])
            postedBy [other] `shouldNotBe` Set.empty
    it "still shows what the report was made from when a resolution left its branch out" $
        for_ [(400, 500), (500, 400)] \(beside, reporting) -> do
            (h, other, own, final) <- branched beside reporting
            let
                txs = baseTxs h <> [other, own, final]
            resolved <- resolving 600 (fst other) txs
            let
                history = txs <> [(mergedTx resolved, [])]
            entriesIn history (snd final) `shouldReturn` (postedBy (baseTxs h) <> postedBy [own])
    it "leaves out what a resolution excluded before the report, while another branch is open" do
        (h, other, own, _) <- branched 400 500
        resolved <- resolving 600 (fst other) (baseTxs h <> [other, own])
        final <- stored <$> fork 700 finalizing (mergedState resolved)
        open <-
            stored
                <$> fork 300 (\e s -> recordTransaction e s payment {rtCounterparty = Nothing}) (historyState h)
        let
            history = baseTxs h <> [open, other, own, (mergedTx resolved, []), final]
        entriesIn history (snd final) `shouldReturn` (postedBy (baseTxs h) <> postedBy [other])
    it "gives the same contributions when all are calculated alongside" do
        h <- reportedHistory
        length (allReports (bookReports (historyState h)))
            `shouldSatisfy` (> 1)
        alongside (reportBreakdowns (baseTxs h)) `shouldBe` reportBreakdowns (baseTxs h)
    it "shows nothing when the ledger does not give what was sealed, or there is no history" do
        h <- reportedHistory
        let
            reports = allReports (bookReports (historyState h))
            -- 最後に転記した仕訳を履歴から落とす
            lastPosted = Set.lookupMax (postedBy (baseTxs h))
            without = [(header, filter (not . posts lastPosted) events) | (header, events) <- baseTxs h]
        reports `shouldNotBe` []
        for_ reports \r -> do
            findBreakdown (reportBreakdowns without) (finalizedId r) `shouldBe` Nothing
            findBreakdown noBreakdowns (finalizedId r) `shouldBe` Nothing
    where
        effectsOf f = sum [minor amount | g <- figureWithDescendants f, (_, amount) <- figureEffects g]
        posts wanted = \case
            JournalEvent (Journal.JournalPosted i _) -> Just i == wanted
            _ -> False
        postedBy txs = Set.fromList [i | (_, events) <- txs, JournalEvent (Journal.JournalPosted i _) <- events]
        entriesIn history events = case [r | ReportEvent (ReportFinalized r) <- events] of
            [r] -> do
                found <- expectJust "the breakdown" (findBreakdown (reportBreakdowns history) (finalizedId r))
                pure
                    ( Set.fromList
                        [ entry
                        | f <- statementFigures (finalizedStatement r)
                        , (LineId entry _, _) <- allContributions found f
                        ]
                    )
            other -> fail ("reports: " <> show (length other))


{- | 共通の履歴と、そこから分かれた記録：別の系列の取引、報告書のある系列の取引と確定。
（履歴・別の系列の取引・報告書の系列の取引・確定）
-}
branched :: Word64 -> Word64 -> IO (History, StoredTx, StoredTx, StoredTx)
branched beside reporting = do
    h <- reportedHistory
    other <-
        fork beside (\e s -> recordTransaction e s payment {rtCounterparty = Nothing}) (historyState h)
    own <- fork reporting (\e s -> recordTransaction e s purchase) (historyState h)
    final <- fork (reporting + 1) finalizing (committedState own)
    pure (h, stored other, stored own, stored final)


finalizing :: CommandEnv -> BookState -> Either AppError (Committed FinalizeReportResponse)
finalizing e s =
    finalizeReport
        e
        s
        (FinalizeReportRequest TrialBalance (AsOf (fromGregorian 2027 12 31)) PostedOnly Nothing [] Nothing)
