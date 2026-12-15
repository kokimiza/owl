-- | プレゼンター：探索検索の結果（FR-SRH-001・002・006・007）。
module Interface.Presenter.Search.ExploreSpec (spec) where

import Test.Hspec

import Data.Text qualified as T

import Application.Command.Env (Committed (..))
import Application.Command.Transaction.RecordTransaction (recordTransaction)
import Application.Port.Resolve.Reference (displayEntryIn)
import Domain.Book (bookLedger)
import Interface.Catalog.Language (Language (..))
import Interface.Presenter.Search.Explore
import Query.ExploratorySearch
import Support.AppFixtures


spec :: Spec
spec = do
    describe "presentExplore" do
        it
            "FR-SRH-001 shows each candidate with its kind, short id and score, after saying the results are approximate"
            do
                c <- expectCommitted . (\s -> recordTransaction (envOn 2) s purchase) =<< bookCreated
                let
                    state = committedState c
                    documents = projectDocuments state
                    view = matchCandidates documents [(documentId d, 1.25) | d <- documents]
                case (documents, presentExplore Japanese state view) of
                    ([d], [approx, fresh, row]) -> do
                        approx `shouldSatisfy` T.isInfixOf "近似"
                        fresh `shouldSatisfy` T.isInfixOf "1 件"
                        case documentKey d of
                            JournalKey e -> row `shouldSatisfy` T.isInfixOf (displayEntryIn (bookLedger state) e)
                            EvidenceKey _ -> expectationFailure "not a journal entry"
                        row `shouldSatisfy` T.isInfixOf "仕訳"
                        row `shouldSatisfy` T.isInfixOf "1.25"
                        row `shouldSatisfy` T.isInfixOf "機材の購入"
                    other -> expectationFailure (show other)
        it "FR-SRH-006 says how many records the index covered even when nothing matched" do
            s <- bookCreated
            presentExplore English s (ExploreView 0 [])
                `shouldSatisfy` \ls -> length ls == 3 && any (T.isInfixOf "0 records") ls && any (T.isInfixOf "No candidates") ls
        it "FR-SRH-002 never shows the internal component name" do
            s <- bookCreated
            let
                shown =
                    concat
                        [ presentExplore lang s (ExploreView 0 []) <> concatMap (presentUnavailable lang) reasons
                        | lang <- [English, Japanese]
                        ]
            filter (T.isInfixOf "shittaka" . T.toLower) shown `shouldBe` []
    describe "presentUnavailable" do
        it "FR-SRH-007 gives the reason and says bookkeeping and the legal search still work" do
            map (length . presentUnavailable English) reasons `shouldBe` replicate (length reasons) 2
            map (T.isInfixOf "legal search" . last . presentUnavailable English) reasons
                `shouldBe` replicate (length reasons) True
    describe "presentQueryError" do
        it "FR-SRH-005 explains each query error without echoing the query" do
            map
                (presentQueryError English)
                [EmptyQuery, QueryTooLong, QueryHasControlCharacter, LimitOutOfRange]
                `shouldSatisfy` \ts -> length ts == 4 && all (not . T.null) ts
            presentQueryError Japanese LimitOutOfRange `shouldSatisfy` T.isInfixOf "100"
    where
        reasons = [SearchMissing, SearchUntrusted, SearchStopped, SearchRejected RejectedDuplicate]
