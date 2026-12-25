-- | 探索検索の画面と索引の更新
module Interface.Tui.Explore
    ( exploring
    , explorer
    , reindex
    , indexing
    )
where

import Brick.BChan (BChan, writeBChan, writeBChanNonBlocking)
import Brick.Types (BrickEvent (..), EventM, nestEventM')
import Brick.Widgets.Edit (Editor, getEditContents, handleEditorEvent)
import Control.Concurrent.MVar (MVar, putMVar, readMVar, takeMVar, tryTakeMVar)
import Control.Exception (tryJust)
import Control.Monad (forever, unless, void)
import Control.Monad.State.Strict (put)
import Data.List (findIndex)
import Data.Maybe (fromMaybe)
import Data.Text (Text)

import Data.Text qualified as T
import Graphics.Vty qualified as Vty

import Infrastructure.OpenBook
import Interface.Catalog.Activity (Activity (..))
import Interface.Catalog.Keys (exploreKeys)
import Interface.Cli (defaultExploreLimit)
import Interface.Controller.Finance.FinanceList
import Interface.Controller.Master.MasterList (moveSelection)
import Interface.Controller.Search.Explore (Asker, ExploreKey (..), Indexer)
import Interface.Presenter.Journal.JournalList (RowView (..))
import Interface.Presenter.Notice (Notice (..), Tone (..))
import Interface.Presenter.Search.Explore
    ( ExploreHitView (..)
    , ExploreTarget (..)
    , Freshness (..)
    , presentExploreHeader
    , presentExploreHits
    , presentNotReady
    , presentQueryError
    , presentUnavailable
    )
import Interface.Tui.Screen
import Interface.Tui.State
import Interface.Tui.Transit
import Interface.View.Name (Name (..))
import Query.ExploratorySearch
    ( ExploreUnavailable (..)
    , SearchDocument
    , matchCandidates
    , mkExploreQuery
    , projectDocuments
    )


-- | 探索検索の画面のキー。
exploring
    :: Tui
    -> Editor Text Name
    -> [Text]
    -> [ExploreHitView]
    -> Int
    -> Vty.Key
    -> [Vty.Modifier]
    -> EventM Name Tui ()
exploring t editor header hits chosen key mods = do
    handled <- dispatch (exploreKeys lang) key mods \case
        CloseExplore -> put t {mode = Browsing, notice = Nothing}
        NextCandidate ->
            put t {mode = Exploring editor header hits (moveSelection (length hits) 1 chosen)}
        PreviousCandidate ->
            put t {mode = Exploring editor header hits (moveSelection (length hits) (-1) chosen)}
        OpenCandidate -> case drop chosen hits of
            hit : _ -> case hitViewTarget hit of
                JournalTarget ref ->
                    put
                        t {
                            journalQuery = mempty
                            , selected =
                                fromMaybe 0 (findIndex ((== ref) . rowRef) (rows t {journalQuery = mempty}))
                            , mode = Browsing
                            , notice = Nothing
                            }
                EvidenceTarget ref ->
                    put
                        t {
                            financeQuery = ref
                            , mode = ViewingFinance EvidenceCheckTab 0
                            , notice = Nothing
                            }
            [] -> pure ()
        RunSearch -> case (mkExploreQuery (T.concat (getEditContents editor)) defaultExploreLimit, explorer t) of
            (Left err, _) -> put t {notice = Just (Notice Failed [presentQueryError lang err])}
            (_, Left said) -> put t {notice = Just said}
            (Right query, Right (documents, ask)) -> transitWith t Searching do
                answer <- measure (openedTiming (openedBook t)) Querying (ask query)
                (,either (const Nothing) (Just . length) answer) <$> pure \current -> case (mode current, answer) of
                    (Exploring e _ _ _, Right candidates) ->
                        let
                            view = matchCandidates documents candidates
                        in
                            current {
                                mode =
                                    Exploring
                                        e
                                        (presentExploreHeader lang Reflecting view)
                                        (presentExploreHits lang (bookState current) view)
                                        0
                                , notice = Nothing
                                }
                    (_, Left why) -> current {notice = Just (Notice Failed (presentUnavailable lang why))}
                    _ -> current
    unless handled do
        edited <- nestEventM' editor (handleEditorEvent (VtyEvent (Vty.EvKey key mods)))
        put t {mode = Exploring edited header hits chosen}
    where
        lang = language t


{- | 探索検索の問い合わせの口と、索引にした射影。索引が今の帳簿の射影を反映していなければ使わず、
準備の進み具合か使えない理由を返す（古い索引の結果を今の結果として見せない、FR-SRH-006・013）。
-}
explorer :: Tui -> Either Notice ([SearchDocument], Asker)
explorer t = case finder t of
    Prepared indexed ask
        | indexed == current -> Right (indexed, ask)
        | otherwise -> Left (presentNotReady lang 0 (length current))
    Preparing indexed total -> Left (presentNotReady lang indexed total)
    Unprepared why -> Left (Notice Failed (presentUnavailable lang why))
    where
        lang = language t
        current = projectDocuments (bookState t)


-- | 帳簿が変わって射影も変わったら、索引を作り直させる（FR-SRH-013）。
reindex :: Tui -> OpenBook -> IO ()
reindex t s =
    unless (projected == projectDocuments (bookState t)) do
        _ <- tryTakeMVar (projections t)
        putMVar (projections t) projected
    where
        projected = projectDocuments (openedState s)


{- | 探索検索の索引を、渡された射影ごとに作り直し続ける（FR-SRH-013）。準備の進み具合・準備完了・失敗を
画面に知らせ、準備ができたら次の射影が届くまで問い合わせの口を開けておく。失敗しても記帳は止めない（FR-SRH-007）。
-}
indexing :: Indexer -> BChan TuiEvent -> MVar [SearchDocument] -> IO ()
indexing indexer events projections' = forever do
    documents <- takeMVar projections'
    let
        total = length documents
        -- 進み具合は詰まれば捨てる（表示だけ）。準備完了と失敗は捨てない
        progress n = void (writeBChanNonBlocking events (Indexing n total))
        serve ask = writeBChan events (Explorable documents ask) >> void (readMVar projections')
    writeBChan events (Indexing 0 total)
    result <- tryJust synchronous (indexer documents progress serve)
    case result of
        Right (Right ()) -> pure ()
        Right (Left why) -> writeBChan events (Unexplorable why)
        Left _ -> writeBChan events (Unexplorable SearchStopped)
