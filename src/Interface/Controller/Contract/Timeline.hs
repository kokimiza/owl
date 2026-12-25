-- | コントローラー：返済の予定の画面（設計書 6.34.7・11.7、FR-SCH-009）。まとまりの開閉と行の選択を持つ。
module Interface.Controller.Contract.Timeline
    ( TimelineKey (..)
    , Timeline (..)
    , startTimeline
    , moveTimeline
    , foldTimeline
    , seekNextDue
    , showRecord
    )
where

import Data.List (findIndex)
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Set (Set)

import Data.Set qualified as Set

import Interface.Presenter.Contract.Timeline (Fold, TimelineRow (..), foldsAround)
import Query.ScheduleView (ScheduleView)


-- | 返済の予定の画面の操作（既定のキーと説明は 'Interface.Catalog.Keys'）。
data TimelineKey
    = TimelineFold
    | TimelineRecord
    | TimelineEntry
    | TimelineNextDue
    | TimelinePrevious
    | TimelineNext
    | TimelinePagePrevious
    | TimelinePageNext
    | TimelineHelp
    | TimelineBack
    | TimelineQuit
    deriving stock (Bounded, Enum, Eq, Ord, Show)


data Timeline record = Timeline {
    timelineSchedule :: ScheduleView
    , timelineOpened :: Set Fold
    , timelineSelected :: Int
    , timelineRecord :: Maybe record
    -- ^ 選んだ行のもとになった記録を見せているなら、その記録
    }
    deriving stock (Eq, Show)


-- | 次の期日のある年を開き、その回を選んで始める。@rowsOf@ は開いたまとまりから行を作る。
startTimeline :: (Set Fold -> [TimelineRow]) -> ScheduleView -> Timeline record
startTimeline rowsOf view = seekNextDue rowsOf (Timeline view Set.empty 0 Nothing)


moveTimeline :: Int -> [TimelineRow] -> Timeline record -> Timeline record
moveTimeline step rows t =
    t {
        timelineSelected = max 0 (min (length rows - 1) (timelineSelected t + step))
        , timelineRecord = Nothing
        }


-- | 選んだまとまりを開くか閉じる。まとまりの行でなければ、そのまま。
foldTimeline :: [TimelineRow] -> Timeline record -> Timeline record
foldTimeline rows t = case listToMaybe (drop (timelineSelected t) rows) >>= tlFold of
    Just one -> t {timelineOpened = toggled one (timelineOpened t), timelineRecord = Nothing}
    Nothing -> t
    where
        toggled one opened
            | one `Set.member` opened = Set.delete one opened
            | otherwise = Set.insert one opened


-- | 次の期日の回を選ぶ。閉じたまとまりの中にあれば、開く。
seekNextDue :: (Set Fold -> [TimelineRow]) -> Timeline record -> Timeline record
seekNextDue rowsOf t =
    t {
        timelineOpened = opened
        , timelineSelected = fromMaybe (timelineSelected t) (findIndex tlIsNext (rowsOf opened))
        , timelineRecord = Nothing
        }
    where
        opened = timelineOpened t <> foldsAround (timelineSchedule t)


showRecord :: record -> Timeline record -> Timeline record
showRecord record t = t {timelineRecord = Just record}
