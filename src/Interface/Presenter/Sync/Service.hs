{- | プレゼンター：同期のプロセスの状態と、起動・停止の結果（FR-SYN-009、設計書 9.9.1）。

終わったプロセスの最後の状態（待受・認証済みの端末）は、今のことのように見せない。
まだ分からないこと（未同期・隔離中の件数）は零とせず、未確認と示す。
-}
module Interface.Presenter.Sync.Service
    ( presentSyncView
    , presentSyncReport
    , presentSyncStart
    , presentSyncStop
    , presentServeEnd
    )
where

import Data.Text (Text)
import Data.Time.Clock (UTCTime)
import Data.Time.Format.ISO8601 (iso8601Show)

import Data.Text qualified as T
import Data.UUID.Types qualified as UUID

import Infrastructure.OpenBook (Failure (NotSaved), SyncFailure (..))
import Interface.Catalog.Cli.Sync
import Interface.Catalog.Language (Language)
import Interface.Catalog.Network.Pulse (StatusText (..), statusText)
import Interface.Presenter.Book.Maintenance (Outcome (..))
import Interface.Presenter.Failure (plainLabels, presentFailure)
import Interface.Presenter.Notice (Notice (..), Tone (..))
import Query.NetworkPulse (LinkStatus (..))
import Query.SyncView (SavedStatus (..), SyncReport (..), SyncView (..))


-- | 動いているプロセスの今の状態（hushway の様子と、認証済みの端末）。
presentSyncView :: Language -> SyncView -> [Text]
presentSyncView lang v = linkText : map (authenticatedPeerText lang . UUID.toText) (syncPeers v)
    where
        linkText = statusText lang False case syncLink v of
            Online -> ListeningWith (syncAddress v) (length (syncPeers v))
            Unreachable failure -> UnreachableWith failure
            EngineAbsent -> NotRunning
            EngineLost stop -> Stopped stop


presentSyncReport :: Language -> SyncReport -> Outcome
presentSyncReport lang report = case (reportServing report, reportStatus report) of
    (True, SavedStatus v) ->
        (if syncLink v == Online then succeeded else warned)
            ( [runningText lang (instant (syncStartedAt v)) (instant (syncChangedAt v))]
                <> presentSyncView lang v
                <> [notSyncedYetText lang]
            )
    (True, UnreadableStatus) -> warned [statusUnreadableText lang, notSyncedYetText lang]
    (True, NoStatus) -> warned [statusNotYetText lang, notSyncedYetText lang]
    (False, NoStatus) -> succeeded [notRunningText lang]
    (False, UnreadableStatus) -> warned [notRunningText lang, statusUnreadableText lang]
    (False, SavedStatus v) ->
        warned
            ( [endedUnaskedText lang (instant (syncChangedAt v))]
                <> [statusText lang False (Stopped stop) | EngineLost stop <- [syncLink v]]
                <> [notRunningText lang]
            )


presentSyncStart :: Language -> Either SyncFailure SyncView -> Outcome
presentSyncStart lang = \case
    Left e -> failed lang e
    Right v -> succeeded ([startedText lang] <> presentSyncView lang v <> [notSyncedYetText lang])


-- | 停止の結果。動いていたかどうか。
presentSyncStop :: Language -> Either SyncFailure Bool -> Outcome
presentSyncStop lang = \case
    Left e -> failed lang e
    Right True -> succeeded [stoppedText lang]
    Right False -> succeeded [nothingToStopText lang]


-- | @owl serve@ が終わったとき。
presentServeEnd :: Language -> Either SyncFailure () -> Outcome
presentServeEnd lang = either (failed lang) (const (succeeded [stoppedText lang]))


-- * 内部


succeeded, warned :: [Text] -> Outcome
succeeded ls = Outcome (Notice Succeeded ls) 0
warned ls = Outcome (Notice Failed ls) 3


failed :: Language -> SyncFailure -> Outcome
failed lang e = Outcome notice 4
    where
        notice = case e of
            SyncNoBook path -> Notice Failed [noBookText lang (T.pack path)]
            SyncStore reason -> presentFailure lang plainLabels (NotSaved reason)
            AlreadyServing -> Notice Failed [alreadyServingText lang]
            EngineGaveUp stop -> Notice Failed [gaveUpText lang, statusText lang False (Stopped stop)]
            StartUnconfirmed -> Notice Failed [startUnconfirmedText lang]
            StartFailed -> Notice Failed [startFailedText lang]
            StopUnconfirmed -> Notice Failed [stopUnconfirmedText lang]


instant :: UTCTime -> Text
instant = T.pack . iso8601Show
