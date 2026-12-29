{- | プレゼンター：同期のプロセスの状態と、起動・停止の結果（FR-SYN-009、設計書 9.9.1）。

終わったプロセスの最後の状態（待受・認証済みの端末）は、今のことのように見せない。
まだ分からないこと（未同期の確定値・最後の活動・競合の有無）は零や「問題なし」とせず、
分からないと示す。競合・Quarantine の表示に、復号した中身は含めない。
-}
module Interface.Presenter.Sync.Service
    ( presentSyncView
    , presentSyncReport
    , presentSyncCounts
    , presentSyncStart
    , presentSyncStop
    , presentServeEnd
    , presentSyncFailure
    , presentConflicts
    , presentResolved
    , presentResolveNoConflict
    , presentResolveMergeable
    , presentResolveBadTip
    , presentResolveAmbiguous
    , presentMergeError
    , presentQuarantine
    , presentQuarantineDiscarded
    , presentQuarantineNotFound
    , presentQuarantineAmbiguous
    , presentQuarantineProtected
    , presentQuarantineDiscardFailed
    )
where

import Data.Text (Text)

import Data.Text qualified as T
import Data.UUID.Types qualified as UUID

import Domain.Shared.Id (displayId)
import Infrastructure.OpenBook (SyncFailure (..))
import Interface.Catalog.Cli.Sync
import Interface.Catalog.Language (Language)
import Interface.Catalog.Network.Pulse (StatusText (..), checkLineText, statusText)
import Interface.Presenter.Book.Maintenance (Outcome (..))
import Interface.Presenter.Sync.Service.Common
import Interface.Presenter.Sync.Service.Conflict
import Interface.Presenter.Sync.Service.Quarantine
import Query.NetworkPulse (LinkStatus (..))
import Query.SyncView (SavedStatus (..), SyncCounts (..), SyncReport (..), SyncView (..))


-- | 動いているプロセスの今の状態（hushway の様子と、認証済みの端末）。
presentSyncView :: Language -> SyncView -> [Text]
presentSyncView lang v =
    linkText
        : map (authenticatedPeerText lang . UUID.toText) (syncPeers v)
            <> map (checkLineText lang) (syncExchangeNotices v)
    where
        linkText = statusText lang False case syncLink v of
            Online -> ListeningWith (syncAddress v) (length (syncPeers v))
            Unreachable failure -> UnreachableWith failure
            EngineAbsent -> NotRunning
            EngineLost stop -> Stopped stop


presentSyncReport :: Language -> SyncReport -> Maybe SyncCounts -> Outcome
presentSyncReport lang report counts =
    downgrade (base <> presentSyncCounts lang counts)
    where
        (base, clean) = case (reportServing report, reportStatus report) of
            (True, SavedStatus v) ->
                ( [runningText lang (instant (syncStartedAt v)) (instant (syncChangedAt v))]
                    <> presentSyncView lang v
                , syncLink v == Online
                )
            (True, UnreadableStatus) -> ([statusUnreadableText lang], False)
            (True, NoStatus) -> ([statusNotYetText lang], False)
            (False, NoStatus) -> ([notRunningText lang], True)
            (False, UnreadableStatus) ->
                ([notRunningText lang, statusUnreadableText lang], False)
            (False, SavedStatus v) ->
                ( [endedUnaskedText lang (instant (syncChangedAt v))]
                    <> [statusText lang False (Stopped stop) | EngineLost stop <- [syncLink v]]
                    <> [notRunningText lang]
                , False
                )
        downgrade lines'
            | clean && countsClean counts = succeeded lines'
            | otherwise = warned lines'


-- | 件数がすべて確かめられ、問題がないか。分からないものがあれば成功にしない。
countsClean :: Maybe SyncCounts -> Bool
countsClean = \case
    Nothing -> False
    Just counts ->
        countsConflict counts == Just False
            && countsConflictTips counts <= 1
            && countsQuarantineTotal counts == 0
            && countsUnsynced counts == Just 0
            && countsTooLarge counts == Just []


presentSyncCounts :: Language -> Maybe SyncCounts -> [Text]
presentSyncCounts lang = \case
    Nothing -> [countsUnknownText lang]
    Just counts ->
        [ maybe (lastActivityUnknownText lang) (lastActivityText lang . instant) (countsLastActivityAt counts)
        , unsyncedLine
        , quarantineCountsText
            lang
            (countsQuarantineWaiting counts)
            (countsQuarantineTotal counts)
            (countsQuarantineTotal counts - countsQuarantineWaiting counts)
        , conflictLine
        ]
            <> [ tooLargeText lang (T.unwords (map displayId records))
               | Just records@(_ : _) <- [countsTooLarge counts]
               ]
        where
            unsyncedLine = case countsUnsynced counts of
                Just count -> unsyncedExactText lang count
                Nothing
                    | countsUnsyncedAtLeast counts > 0 ->
                        unsyncedAtLeastText lang (countsUnsyncedAtLeast counts)
                    | otherwise -> unsyncedUnknownText lang
            conflictLine = case countsConflict counts of
                Just True -> conflictYesText lang (countsConflictTips counts)
                Just False
                    | countsConflictTips counts > 1 ->
                        mergeableDivergenceText lang (countsConflictTips counts)
                    | otherwise -> conflictNoText lang
                Nothing -> conflictUnknownText lang


presentSyncStart :: Language -> Either SyncFailure SyncView -> Outcome
presentSyncStart lang = \case
    Left e -> failed lang e
    Right v -> succeeded ([startedText lang] <> presentSyncView lang v)


presentSyncStop :: Language -> Either SyncFailure Bool -> Outcome
presentSyncStop lang = \case
    Left e -> failed lang e
    Right True -> succeeded [stoppedText lang]
    Right False -> succeeded [nothingToStopText lang]


-- | @owl serve@ が終わったとき。
presentServeEnd :: Language -> Either SyncFailure () -> Outcome
presentServeEnd lang = either (failed lang) (const (succeeded [stoppedText lang]))


presentSyncFailure :: Language -> SyncFailure -> Outcome
presentSyncFailure = failed
