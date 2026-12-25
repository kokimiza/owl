-- | プレゼンター：サインインと承認の画面、画面の上部の主体（設計書 11.7.4）。
module Interface.Presenter.Actor.Phone
    ( PhoneAsk (..)
    , PhoneProgress (..)
    , PhoneScreen (..)
    , beginPhone
    , advancePhone
    , presentPhone
    , presentSubject
    , localClock
    )
where

import Data.Text (Text)
import Data.Time.Clock (UTCTime)
import Data.Time.Format (defaultTimeLocale, formatTime)
import Data.Time.LocalTime (TimeZone, utcToLocalTime)

import Data.Text qualified as T

import Domain.Event (DomainEvent)
import Infrastructure.OpenBook (PhoneStep (..))
import Interface.Catalog.Actor.Phone (PhoneText (..), phoneText)
import Interface.Catalog.Event (eventNameText)
import Interface.Catalog.Language (Language)
import Interface.Catalog.Token (clockFormat)
import Interface.Presenter.Actor.Subject (subjectText)
import Interface.Presenter.History.Log (joinTexts)
import Query.ActorView (SubjectView)
import Query.Log (eventNames)


-- | スマートフォンに確認を求めること。
data PhoneAsk
    = -- | サインインする利用者の表示名
      AskSignIn Text
    | -- | 承認する記録の内容
      AskApproval [DomainEvent]
    deriving stock (Eq, Show)


-- | 求めたことと、進み具合。QR はスマートフォンが近くに現れたら消す。
data PhoneProgress = PhoneProgress {
    progressAsk :: PhoneAsk
    , progressQr :: Maybe Text
    , progressStage :: PhoneText
    }
    deriving stock (Eq, Show)


data PhoneScreen = PhoneScreen {
    phoneTitle :: Text
    , phoneLines :: [Text]
    , phoneQr :: Maybe Text
    , phoneStage :: Text
    , phoneHint :: Text
    }
    deriving stock (Eq, Show)


beginPhone :: PhoneAsk -> PhoneProgress
beginPhone asked = PhoneProgress asked Nothing SayPreparing


advancePhone :: PhoneStep -> PhoneProgress -> PhoneProgress
advancePhone step progress = case step of
    ShowQr image -> progress {progressQr = Just image, progressStage = SayScan}
    AwaitingPhone -> progress {progressStage = SayScan}
    PhoneFound -> progress {progressQr = Nothing, progressStage = SayNearby}
    PhoneConnected -> progress {progressQr = Nothing, progressStage = SayConnected}


presentPhone :: Language -> PhoneProgress -> PhoneScreen
presentPhone lang progress =
    PhoneScreen
        (say title)
        [say content, say SayDisclosure]
        (progressQr progress)
        (say (progressStage progress))
        (say SayCancel)
    where
        say = phoneText lang
        (title, content) = case progressAsk progress of
            AskSignIn name -> (SaySignInTitle, SaySignInAs name)
            AskApproval events -> (SayApprovalTitle, SayApproving (joinTexts lang (map (eventNameText lang) (eventNames events))))


-- | 画面の上部に常に示す主体（FR-ACT-003）。サインイン中なら、端末の時刻帯での期限を添える。
presentSubject :: Language -> TimeZone -> Maybe UTCTime -> SubjectView -> Text
presentSubject lang zone expires subject = case expires of
    Nothing -> subjectText lang subject
    Just end -> phoneText lang (SayUntil (subjectText lang subject) (localClock zone end))


-- | 端末の時刻帯での時刻。
localClock :: TimeZone -> UTCTime -> Text
localClock zone = T.pack . formatTime defaultTimeLocale clockFormat . utcToLocalTime zone
