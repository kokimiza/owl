-- | 帳簿と原本への操作をプレゼンテーション層に公開する。
module Infrastructure.OpenBook
    ( module Infrastructure.OpenBook.Actor
    , module Infrastructure.OpenBook.Peers
    , module Infrastructure.OpenBook.Session

      -- * パスキーの儀式（6.25.8。hasskey を使う入口は基盤層だけ）
    , PasskeyFailure (..)
    , registerPasskey
    , authenticatePasskey
    , authenticateStoredCredential
    , passkeyOptions
    , module Infrastructure.Originals
    , module Infrastructure.ExportFile
    , module Infrastructure.Sync.Control

      -- * 同期（競合・Quarantine・件数・原本の取得、設計書 9.11）
    , ConflictKind (..)
    , ConflictReport (..)
    , TrialBalanceDifference (..)
    , MergeError (..)
    , QuarantineReason (..)
    , Quarantined (..)
    , syncConflicts
    , resolveConflict
    , listQuarantine
    , discardQuarantine
    , syncCounts
    , quarantineWaiting
    , isWaitingReason
    , FetchError (..)
    , FetchResult (..)
    , fetchOriginal
    )
where

import Hasskey (Options, defaultOptions)

import Application.Command.Merge
    ( ConflictKind (..)
    , ConflictReport (..)
    , MergeError (..)
    , TrialBalanceDifference (..)
    )
import Infrastructure.ExportFile
import Infrastructure.OpenBook.Actor
import Infrastructure.OpenBook.Peers
import Infrastructure.OpenBook.Session
import Infrastructure.Originals
import Infrastructure.Passkey
    ( PasskeyFailure (..)
    , authenticatePasskey
    , authenticateStoredCredential
    , registerPasskey
    )
import Infrastructure.Sync.Control (SyncFailure (..), startSync, stopSync, syncBook, syncReport)
import Infrastructure.Sync.Fetch (FetchError (..), FetchResult (..), fetchOriginal)
import Infrastructure.Sync.Overview (isWaitingReason, quarantineWaiting, syncCounts)
import Infrastructure.Sync.Store
    ( QuarantineReason (..)
    , Quarantined (..)
    , discardQuarantine
    , listQuarantine
    , resolveConflict
    , syncConflicts
    )


-- Session は保存先に依存する操作からも使うため、再公開はこの入口だけで行う。

-- | スマートフォンとの本人確認の既定（QR を標準出力に示す）。
passkeyOptions :: Options
passkeyOptions = defaultOptions
