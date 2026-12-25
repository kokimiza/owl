{-# LANGUAGE TemplateHaskell #-}

{- | 文言：画面の遷移を待つ間に右下へ出す処理中の表示（設計書 11.7.1）。
文言の正本は @messages/activity/@ の JSON 定義。
-}
module Interface.Catalog.Activity
    ( Activity (..)
    , activityText
    , elapsedText
    , doneText
    , doneGlyph
    , foundText
    , tookText
    , breakdownText
    )
where

import Data.Text (Text)
import Data.Word (Word64)
import Haraglide.TH (defaultSettings, haraglideDispatcher, settingsBaseLocale, settingsDirectory)

import Data.Text qualified as T

import Infrastructure.OpenBook (Stage (..))
import Interface.Catalog.Language (Language, localeOf)


$( haraglideDispatcher
    defaultSettings {
        settingsDirectory = "messages/activity"
        , settingsBaseLocale = "en"
        }
    ["en", "ja"]
 )


-- | 待っている処理。
data Activity
    = CreatingBook
    | RecordingTransaction
    | ReversingJournal
    | SavingSettings
    | SavingMaster
    | Searching
    | TracingGrounds
    | DerivingSchedule
    | SigningIn
    | SigningOut
    deriving stock (Bounded, Enum, Eq, Show)


activityText :: Language -> Activity -> Text
activityText lang = \case
    CreatingBook -> activityCreatingBook (localeOf lang)
    RecordingTransaction -> activityRecordingTransaction (localeOf lang)
    ReversingJournal -> activityReversingJournal (localeOf lang)
    SavingSettings -> activitySavingSettings (localeOf lang)
    SavingMaster -> activitySavingMaster (localeOf lang)
    Searching -> activitySearching (localeOf lang)
    TracingGrounds -> activityTracingGrounds (localeOf lang)
    DerivingSchedule -> activityDerivingSchedule (localeOf lang)
    SigningIn -> activitySigningIn (localeOf lang)
    SigningOut -> activitySigningOut (localeOf lang)


-- | 終わった処理の名前（設計書 11.7.3）。成功・失敗によらない名前にし、結果は通知に任せる。
doneText :: Language -> Activity -> Text
doneText lang = \case
    CreatingBook -> doneCreatingBook (localeOf lang)
    RecordingTransaction -> doneRecordingTransaction (localeOf lang)
    ReversingJournal -> doneReversingJournal (localeOf lang)
    SavingSettings -> doneSavingSettings (localeOf lang)
    SavingMaster -> doneSavingMaster (localeOf lang)
    Searching -> doneSearching (localeOf lang)
    TracingGrounds -> doneTracingGrounds (localeOf lang)
    DerivingSchedule -> doneDerivingSchedule (localeOf lang)
    SigningIn -> doneSigningIn (localeOf lang)
    SigningOut -> doneSigningOut (localeOf lang)


-- | 完了の行の記号。
doneGlyph :: Text
doneGlyph = "✓"


-- | 照会の件数。
foundText :: Language -> Int -> Text
foundText lang = found (localeOf lang)


-- | かかった秒数（ナノ秒から、小数第 2 位までに丸める）。
tookText :: Language -> Word64 -> Text
tookText lang = took (localeOf lang) . secondsText


-- | 段階ごとの内訳（設計書 11.7.3）。測った段階だけを括弧で添え、何も測っていなければ何も添えない。
breakdownText :: Language -> [(Stage, Word64)] -> Text
breakdownText _ [] = mempty
breakdownText lang stages =
    breakdown
        (localeOf lang)
        (T.intercalate " · " [stagePart (localeOf lang) (secondsText n) (stageName s) | (s, n) <- stages])
    where
        stageName = \case
            Reading -> stageReading (localeOf lang)
            Saving -> stageSaving (localeOf lang)
            Querying -> stageQuerying (localeOf lang)


secondsText :: Word64 -> Text
secondsText nanoseconds = T.show whole <> "." <> T.justifyRight 2 '0' (T.show fraction)
    where
        (whole, fraction) = ((nanoseconds + 5_000_000) `div` 10_000_000) `divMod` 100


-- | 待った秒数（1 秒以上のときだけ添える）。
elapsedText :: Language -> Int -> Text
elapsedText lang = elapsed (localeOf lang)
