{- | プレゼンター：画面の遷移を待つ間の処理中の表示（設計書 11.7.1）と、終わった後の完了の表示（11.7.3）。

通信の表示とは別の区画に、通信の行とは別の色で出す。待っている間は薄くならない。
完了の行は、通信の行と同じく時間とともに薄くなって消える。
-}
module Interface.Presenter.Activity
    ( ActivityRow (..)
    , Completion (..)
    , presentActivity
    , presentCompletion
    )
where

import Data.Text (Text)
import Data.Time.Clock (NominalDiffTime, UTCTime, diffUTCTime)

import Infrastructure.OpenBook (Elapsed (..), Stage)
import Interface.Catalog.Activity
    ( Activity
    , activityText
    , breakdownText
    , doneGlyph
    , doneText
    , elapsedText
    , foundText
    , tookText
    )
import Interface.Catalog.Language (Language)
import Interface.Presenter.Network.Pulse (Fade, fadeAt, spinner)


-- | 右下の処理の行。@activityFade@ は完了の行の薄さで、処理中の行（薄くならない）では 'Nothing'。
data ActivityRow = ActivityRow {
    activityGlyph :: Text
    , activityLine :: Text
    , activityFade :: Maybe Fade
    }
    deriving stock (Eq, Show)


-- | 終わった処理：名前・照会なら件数・かかった時間・終わった時刻（設計書 11.7.3）。
data Completion = Completion {
    completedActivity :: Activity
    , completedCount :: Maybe Int
    , completedTook :: Elapsed
    , completedStages :: [(Stage, Elapsed)]
    -- ^ 基盤層が測った段階ごとの内訳（測った段階だけ）
    , completedAt :: UTCTime
    }
    deriving stock (Eq, Show)


-- | 時刻 @now@、スピナーのコマ @frame@ で、@since@ から待っている @activity@ の行。
presentActivity :: Language -> UTCTime -> Int -> (Activity, UTCTime) -> ActivityRow
presentActivity lang now frame (activity, since) =
    ActivityRow (spinner frame) (activityText lang activity <> waited) Nothing
    where
        seconds = floor (diffUTCTime now since) :: Int
        waited
            | seconds >= 1 = elapsedText lang seconds
            | otherwise = mempty


-- | 時刻 @now@ での完了の行。@lifetime@ 秒を過ぎたら消える（'Nothing'）。
presentCompletion :: Language -> NominalDiffTime -> UTCTime -> Completion -> Maybe ActivityRow
presentCompletion lang lifetime now done =
    ActivityRow
        doneGlyph
        (doneText lang (completedActivity done) <> count <> tookText lang nanoseconds <> stages)
        . Just
        <$> fadeAt lifetime (diffUTCTime now (completedAt done))
    where
        Elapsed nanoseconds = completedTook done
        count = maybe mempty (foundText lang) (completedCount done)
        stages = breakdownText lang [(stage, n) | (stage, Elapsed n) <- completedStages done]
