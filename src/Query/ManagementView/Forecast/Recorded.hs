{- | 過去のある日の終わりに、そこまでに記録した分だけで組み立てた帳簿（FR-MGT-013、設計書 6.24.7.6）。

予測の検証には、会計日ではなく記録した日時で切った帳簿を使う。後から遡って記録した決済や訂正は、その日の予測には
使えなかったので、混ぜると検証が良く見えすぎる。
-}
module Query.ManagementView.Forecast.Recorded
    ( RecordedOn
    , recordedOn
    )
where

import Data.Time.Calendar (Day)
import Data.Time.LocalTime (LocalTime (..), TimeOfDay (..), TimeZone, localTimeToUTC)

import Domain.Book (BookState)
import Domain.Book.Transaction (TxHeader)
import Domain.Event (DomainEvent)
import Query.History (RecordedAt (..), asRecordedAt)


-- | 組み立て直せない日はない。その日の検証はしない。
type RecordedOn = Day -> Maybe BookState


recordedOn :: TimeZone -> [(TxHeader, [DomainEvent])] -> RecordedOn
recordedOn zone history day =
    either (const Nothing) Just (asRecordedAt (AtTime endOfDay) history)
    where
        endOfDay = localTimeToUTC zone (LocalTime day (TimeOfDay 23 59 59.999999999999))
