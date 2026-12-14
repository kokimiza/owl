{- | 読み取りモデル：同期のプロセス（@owl serve@）の様子（FR-SYN-009、設計書 9.9.1）。

通信の様子（'NetworkPulseView'）のうち、別のプロセスに見せてよいものだけを持つ。会計データ・Exporter の値・証明は含まない。
ponytail: 最終同期日時・未同期・隔離中の件数は、記録の転送（Phase 9）ができてから足す。それまでは零とせず、示せないと伝える。
-}
module Query.SyncView
    ( SyncView (..)
    , SyncReport (..)
    , SavedStatus (..)
    , syncView
    )
where

import Data.List (nub)
import Data.Text (Text)
import Data.Time.Clock (UTCTime)
import Data.UUID.Types (UUID)

import Data.Map.Strict qualified as Map

import Query.NetworkPulse (LinkStatus, NetworkPulseView (..))


data SyncView = SyncView {
    syncLink :: LinkStatus
    , syncAddress :: Maybe Text
    , syncPeers :: [UUID]
    -- ^ 認証済みの端末。同じ端末との接続が複数あっても一度だけ
    , syncStartedAt :: UTCTime
    , syncChangedAt :: UTCTime
    -- ^ この状態になった時刻（今も変わらないことは、プロセスが動いているかで判断する）
    }
    deriving stock (Eq, Show)


-- | 保存された状態。読めないものを「ない」とは扱わない。
data SavedStatus = NoStatus | UnreadableStatus | SavedStatus SyncView
    deriving stock (Eq, Show)


-- | いまプロセスが動いているかと、最後に保存された状態。
data SyncReport = SyncReport {
    reportServing :: Bool
    , reportStatus :: SavedStatus
    }
    deriving stock (Eq, Show)


-- | 開始した時刻と現在の時刻を添えて、通信の様子から作る。
syncView :: UTCTime -> UTCTime -> NetworkPulseView -> SyncView
syncView started now pulse =
    SyncView (pulseLink pulse) (pulseAddress pulse) (nub (Map.elems (pulsePeers pulse))) started now
