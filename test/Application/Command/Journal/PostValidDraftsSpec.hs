-- | 確定できる下書き仕訳の一括の確定（FR-JNL-008）。
module Application.Command.Journal.PostValidDraftsSpec (spec) where

import Test.Hspec

import Application.Command.Env
import Application.Command.Error (AppError (..))
import Application.Command.Journal.CreateDraftJournal (createDraftJournal)
import Application.Command.Journal.PostValidDrafts
import Application.Command.Transaction.RecordTransaction (recordTransaction)
import Application.Port.Journal.CreateDraftJournal (CreateDraftJournalRequest (..))
import Application.Port.Journal.PostValidDrafts
import Application.Port.Resolve.Reference (resolveEntry)
import Application.Port.Transaction.RecordTransaction (RecordTransactionRequest (..))
import Domain.Book
import Domain.Ledger.Journal (EntryStatus (..), entryStatus, findEntry)
import Support.AppFixtures


spec :: Spec
spec = describe "postValidDrafts" $ do
    it "FR-JNL-008 posts the valid drafts and leaves the ones the rules refuse, naming both" $ do
        s <- bookCreated
        good <- expectCommitted (recordTransaction (envOn 2) s purchase {rtPost = False})
        bad <-
            expectCommitted
                ( createDraftJournal
                    (envOn 3)
                    (committedState good)
                    draftRequest {cjLines = take 1 (cjLines draftRequest)}
                )
        c <-
            expectCommitted (postValidDrafts (envOn 4) (committedState bad) (PostValidDraftsRequest Nothing))
        let
            statusOf ref = do
                entry <- expectResolved (resolveEntry (bookLedger (committedState c)) ref)
                pure (entryStatus <$> findEntry entry (bookLedger (committedState c)))
        posted <- traverse statusOf (responsePostedDrafts (committedResponse c))
        remaining <- traverse statusOf (responseRemainingDrafts (committedResponse c))
        (posted, remaining) `shouldBe` ([Just Posted], [Just Draft])
    it "reports the rules that refused when no draft can be posted" $ do
        s <- bookCreated
        bad <-
            expectCommitted
                (createDraftJournal (envOn 3) s draftRequest {cjLines = take 1 (cjLines draftRequest)})
        postValidDrafts (envOn 4) (committedState bad) (PostValidDraftsRequest Nothing)
            `shouldSatisfy` isRejected
    it "touches only the drafts of the given period" $ do
        s <- bookCreated
        good <- expectCommitted (recordTransaction (envOn 2) s purchase {rtPost = False})
        postValidDrafts (envOn 4) (committedState good) (PostValidDraftsRequest (Just "2027-12")) `shouldSatisfy` \case
            Left NothingToRecord -> True
            _ -> False
