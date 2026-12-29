{- | 帳簿の状態の入口（@owl status@、FR-BOOK-005・UX-004）。

帳簿を開き、今日の日付で状態を照会して示す。正本と同期の状態は開いた帳簿から添える。業務規則は持たない。
-}
module Interface.Controller.Book.Status
    ( runStatus
    )
where

import Data.Maybe (isNothing)
import Data.Text (Text)
import Data.Time.LocalTime (getZonedTime, localDay, zonedTimeToLocalTime, zonedTimeToUTC)
import Data.UUID.Types (UUID)

import Data.Text qualified as T

import Domain.Book (bookChart, bookMembership, bookYears)
import Domain.Book.Account (code, findAccount, name)
import Domain.Book.Context (findBookPeriod)
import Domain.Membership (Member (..), findAllMembers)
import Domain.Period.FiscalYear (PeriodId (..), PeriodLookupResult (InPeriod), findNamedRange)
import Domain.Shared.Actor (declaredUser)
import Domain.Shared.DateRange (rangeStart)
import Domain.Shared.Id (Id (..))
import Infrastructure.OpenBook
import Interface.Catalog.Cli.Status (StatusText (NoBook, UnknownPeriod), statusText)
import Interface.Catalog.Language (Language)
import Interface.Catalog.Token (defaultActorName)
import Interface.Controller.Sandbox.Working (framed)
import Interface.Presenter.Book.Maintenance (Outcome (..), integrityWarnings)
import Interface.Presenter.Book.Status (StoreState (..), presentStatus)
import Interface.Presenter.Failure (plainLabels, presentFailure)
import Interface.Presenter.Notice (Notice (..), Tone (..))
import Query.NetworkPulse (isNoticeCheck)
import Query.StatusView (statusView)
import Query.SyncView (SavedStatus (SavedStatus), SyncReport (..), SyncView (syncPeers))


runStatus :: Language -> KeyStore -> UUID -> FilePath -> Maybe Text -> IO Outcome
runStatus lang keys peer root wanted =
    openWorkingBook keys peer (declaredUser defaultActorName) root >>= \case
        Left err -> pure (Outcome (presentFailure lang plainLabels (NotSaved err)) 4)
        Right book
            | isNothing (openedRepository book) ->
                pure (Outcome (Notice Failed [statusText lang NoBook]) 4)
            | otherwise -> framed lang book do
                now <- getZonedTime
                sync <- syncReport root
                let
                    today = localDay (zonedTimeToLocalTime now)
                    state = openedState book
                    connected = case (reportServing sync, reportStatus sync) of
                        (True, SavedStatus v) -> Just (length (syncPeers v))
                        _ -> Nothing
                    others =
                        [ m
                        | m <- findAllMembers (bookMembership state)
                        , isNothing (memberRevokedAt m)
                        , memberPeer m /= Id peer
                        ]
                    accountText i = maybe mempty (\a -> T.unwords [code a, name a]) (findAccount i (bookChart state))
                    store =
                        StoreState
                            (length (openedTips book))
                            (openedDiverged book)
                            (length (reportProblems (openedReport book)))
                            (integrityWarnings (openedReport book))
                            (length others)
                            connected
                            (filter isNoticeCheck (openedChecks book))
                    shown range =
                        Outcome
                            ( Notice
                                Succeeded
                                (presentStatus lang accountText store (statusView range today (zonedTimeToUTC now) state))
                            )
                            0
                pure case wanted of
                    Nothing -> shown Nothing
                    -- 会計期間（月）だけを受け付ける
                    Just period
                        | Just range <- findNamedRange period (bookYears state)
                        , InPeriod (PeriodId found) _ <- findBookPeriod state (rangeStart range)
                        , found == period ->
                            shown (Just range)
                        | otherwise -> Outcome (Notice Failed [statusText lang (UnknownPeriod period)]) 1
