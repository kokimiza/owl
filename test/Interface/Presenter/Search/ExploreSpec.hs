-- | プレゼンター：探索検索の結果（FR-SRH-001・002・006・007）。
module Interface.Presenter.Search.ExploreSpec (spec) where

import Data.List (unsnoc)
import Test.Hspec

import Data.Text qualified as T

import Application.Command.Env (Committed (..))
import Application.Command.Transaction.RecordTransaction (recordTransaction)
import Application.Port.Resolve.Reference (displayEntryIn)
import Domain.Book (bookLedger)
import Interface.Catalog.Language (Language (..))
import Interface.Presenter.Activity (ActivityRow (..))
import Interface.Presenter.Notice (Notice (..))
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
                case (documents, presentExplore Japanese RebuiltNow state view) of
                    ([d], approx : scope : meaning : fresh : [row]) -> do
                        approx `shouldSatisfy` T.isInfixOf "近似"
                        scope `shouldSatisfy` T.isInfixOf "対象"
                        meaning `shouldSatisfy` T.isInfixOf "会計上の根拠ではありません"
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
            presentExplore English RebuiltNow s (ExploreView 0 [])
                `shouldSatisfy` \ls -> length ls == 5 && any (T.isInfixOf "0 records") ls && any (T.isInfixOf "No candidates") ls
        it "FR-SRH-002 never shows the internal component name" do
            s <- bookCreated
            let
                shown =
                    concat
                        [ presentExplore lang f s (ExploreView 0 []) <> concatMap (presentUnavailable lang) reasons
                        | lang <- [English, Japanese]
                        , f <- [RebuiltNow, Reflecting]
                        ]
                        <> [ t
                           | lang <- [English, Japanese]
                           , t <- activityLine (presentIndexing lang 0 1 2) : noticeLines (presentNotReady lang 1 2)
                           ]
            filter (T.isInfixOf "shittaka" . T.toLower) shown `shouldBe` []
        it "FR-SRH-006 tells a screen index that reflects the book from one rebuilt just now" do
            s <- bookCreated
            let
                second f = take 1 (drop 3 (presentExplore English f s (ExploreView 3 [])))
            second RebuiltNow `shouldSatisfy` all (T.isInfixOf "rebuilt")
            second Reflecting `shouldSatisfy` all (T.isInfixOf "reflects 3 records")
    describe "presentIndexing" do
        it "FR-SRH-013 shows how many records are indexed out of how many, in each language" do
            activityLine (presentIndexing English 0 64 130) `shouldSatisfy` T.isInfixOf "64/130"
            activityLine (presentIndexing Japanese 0 64 130) `shouldSatisfy` T.isInfixOf "64/130"
            activityLine (presentIndexing Japanese 0 0 0) `shouldSatisfy` T.isInfixOf "準備中"
        it "FR-SRH-013 says the screen opens once ready when it is opened too early" do
            presentNotReady Japanese 5 10 `shouldSatisfy` \n -> any (T.isInfixOf "5/10") (noticeLines n)
    describe "presentUnavailable" do
        it "FR-SRH-007 gives the reason and says bookkeeping and the legal search still work" do
            map (length . presentUnavailable English) reasons `shouldBe` replicate (length reasons) 2
            map (maybe False (T.isInfixOf "legal search" . snd) . unsnoc . presentUnavailable English) reasons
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
