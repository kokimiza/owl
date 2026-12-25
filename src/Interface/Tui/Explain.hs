-- | 説明と返済の予定の画面のキー
module Interface.Tui.Explain
    ( explain
    , explaining
    , openSchedule
    , scheduling
    )
where

import Brick.Main (halt)
import Brick.Types (EventM)
import Control.Exception (evaluate)
import Control.Monad (void)
import Control.Monad.State.Strict (put)
import Data.Text (Text)

import Data.Text qualified as T
import Graphics.Vty qualified as Vty

import Domain.Contract
    ( Contract
    , contractContent
    , contractId
    , contractTitle
    )
import Domain.Shared.Ref (EntityRef (RefJournal))
import Infrastructure.OpenBook
import Interface.Catalog.Activity (Activity (..))
import Interface.Catalog.Contract.Schedule (sayNoEntryMatched, sayNoRecord, sayNoTerms)
import Interface.Catalog.Keys (explainKeys, timelineKeys)
import Interface.Controller.Contract.Timeline
import Interface.Controller.History.Manage (recordedLines)
import Interface.Controller.Traceability.Browse
import Interface.Presenter.Contract.Timeline (TimelineRow (..), timelineRows)
import Interface.Presenter.Notice (Notice (..), Tone (..))
import Interface.Presenter.Traceability.Explain (ExplainSubject (..), presentTraceError)
import Interface.Tui.Screen
import Interface.Tui.State
import Interface.Tui.Transit
import Interface.View.Name (Name (..))
import Query.ScheduleView (scheduleViews, viewContract, viewLines)
import Query.Traceability
    ( NodeRef (EntityNode)
    , TraceProjection
    , projectTrace
    )


-- | 関係は Tx の履歴から作るので時間がかかりうる。遷移として待つ
explain :: Tui -> ExplainSubject -> EventM Name Tui ()
explain t subject = transitWith t TracingGrounds do
    let
        projected = projectTrace (openedTxHistory (openedBook t))
    _ <- evaluate projected
    pure . (,Nothing) $ \current -> case projected of
        Right projection ->
            current {mode = Explaining projection (startTrail subject) (mode current), notice = Nothing}
        Left e ->
            current {notice = Just (Notice Failed [presentTraceError (language current) (bookState current) e])}


-- | 説明の画面のキー。
explaining :: Tui -> TraceProjection -> Trail -> Mode -> Vty.Key -> EventM Name Tui ()
explaining t projection trail back key = void $ dispatch (explainKeys (language t)) key [] \case
    ExplainPrevious -> move (-1)
    ExplainNext -> move 1
    ExplainPagePrevious -> move (-10)
    ExplainPageNext -> move 10
    ExplainFollow -> put t {mode = Explaining projection (followTrail lines' trail) back}
    ExplainBack -> put t {mode = maybe back (\previous -> Explaining projection previous back) (backTrail trail)}
    ExplainHelp -> put t {helpOpen = True}
    ExplainQuit -> halt
    where
        lines' = explained t projection trail
        move step = put t {mode = Explaining projection (moveTrail step lines' trail) back}


-- | 予定は Tx の履歴（記録した Tx の対応付け）から作るので、遷移として待つ
openSchedule :: Tui -> Contract -> EventM Name Tui ()
openSchedule t contract = transitWith t DerivingSchedule do
    let
        found =
            [ view
            | view <- scheduleViews (today t) Nothing (openedTxHistory (openedBook t)) (bookState t)
            , contractId (viewContract view) == contractId contract
            ]
    _ <- evaluate (length (foldMap (either (const []) id . viewLines) found))
    pure . (,Nothing) $ \current -> case found of
        view : _ ->
            current {
                mode =
                    Scheduling
                        (startTimeline (timelineRows (language current) (bookState current) (txIds current) view) view)
                        (mode current)
                , notice = Nothing
                }
        [] ->
            current {
                notice =
                    Just (Notice Failed [sayNoTerms (language current) (contractTitle (contractContent contract))])
                }


-- | 返済の予定の画面のキー。
scheduling :: Tui -> Timeline [Text] -> Mode -> Vty.Key -> EventM Name Tui ()
scheduling t timeline back key = void $ dispatch (timelineKeys (language t)) key [] \case
    TimelinePrevious -> move (-1)
    TimelineNext -> move 1
    TimelinePagePrevious -> move (-10)
    TimelinePageNext -> move 10
    TimelineFold -> put t {mode = Scheduling (foldTimeline shownRows timeline) back}
    TimelineNextDue -> put t {mode = Scheduling (seekNextDue rowsOf timeline) back}
    TimelineRecord -> case take 1 (drop (timelineSelected timeline) shownRows) >>= foldMap pure . tlRecordedIn of
        [] -> put t {mode = Scheduling (showRecord [sayNoRecord lang] timeline) back}
        tx : _ -> transitWith t TracingGrounds do
            let
                shownRecord = recordedLines lang (timeZone t) (openedBook t) tx
            _ <- evaluate (sum (map T.length shownRecord))
            pure (\current -> current {mode = Scheduling (showRecord shownRecord timeline) back}, Nothing)
    TimelineEntry -> case take 1 (drop (timelineSelected timeline) shownRows) >>= foldMap pure . tlEntry of
        [] -> put t {notice = Just (Notice Failed [sayNoEntryMatched lang])}
        entry : _ -> explain t (RecordSubject (EntityNode (RefJournal entry)))
    TimelineHelp -> put t {helpOpen = True}
    TimelineBack -> put t {mode = back, notice = Nothing}
    TimelineQuit -> halt
    where
        lang = language t
        rowsOf = timelineRows lang (bookState t) (txIds t) (timelineSchedule timeline)
        shownRows = rowsOf (timelineOpened timeline)
        move step = put t {mode = Scheduling (moveTimeline step shownRows timeline) back}
