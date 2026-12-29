{- | 読み取りモデル：同期のプロセス（@owl serve@）の様子（FR-SYN-009、設計書 9.9.1）。

通信の様子（'NetworkPulseView'）のうち、別のプロセスに見せてよいものだけを持つ。会計データ・Exporter の値・証明は含まない。
件数（'SyncCounts'）は分からないものを零とせず、未同期は確定できる場合だけ確定値とし、
それ以外は既知の Manifest から言える下限だけを添える。
-}
module Query.SyncView
    ( SyncView (..)
    , SyncReport (..)
    , SavedStatus (..)
    , SyncCounts (..)
    , ManifestSummary (..)
    , syncView
    , estimateUnsynced
    )
where

import Data.Containers.ListUtils (nubOrd)
import Data.Text (Text)
import Data.Time.Clock (UTCTime)
import Data.UUID.Types (UUID)

import Data.Map.Strict qualified as Map

import Domain.Shared.Id (Id, Kind (KTx))
import Query.NetworkPulse (LinkStatus, NetworkPulseView (..), TrustCheck)


data SyncView = SyncView {
    syncLink :: LinkStatus
    , syncAddress :: Maybe Text
    , syncPeers :: [UUID]
    -- ^ 認証済みの端末。同じ端末との接続が複数あっても一度だけ
    , syncStartedAt :: UTCTime
    , syncChangedAt :: UTCTime
    -- ^ この状態になった時刻（今も変わらないことは、プロセスが動いているかで判断する）
    , syncExchangeNotices :: [TrustCheck]
    -- ^ やり取りで蓄積した注意。消えたことにはしない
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
syncView :: UTCTime -> UTCTime -> [TrustCheck] -> NetworkPulseView -> SyncView
syncView started now notices pulse =
    SyncView
        (pulseLink pulse)
        (pulseAddress pulse)
        (nubOrd (Map.elems (pulsePeers pulse)))
        started
        now
        notices


{- | @owl sync status@ に添える件数（FR-SYN-009）。

'countsLastActivityAt' は、この端末に残っている受信の記録（Quarantine に入った時刻と、
他の端末の Manifest をこの端末に書いた時刻）のうち最も新しいもの。同期が完了した
ことの証明ではない。記録がなければ 'Nothing'（「同期したことがない」とは言わない）。
'countsUnsynced' は、他の現役端末すべての Manifest が自端末と同じ Tx 集合を指すと
確定できる場合だけ 'Just'。それ以外は 'Nothing' で、'countsUnsyncedAtLeast' に
既知の Manifest から言える下限を持つ。'countsConflict' が 'Nothing' なら競合の有無を
確かめられていない。
-}
data SyncCounts = SyncCounts {
    countsLastActivityAt :: Maybe UTCTime
    , countsUnsynced :: Maybe Int
    , countsUnsyncedAtLeast :: Int
    , countsQuarantineWaiting :: Int
    , countsQuarantineTotal :: Int
    , countsConflict :: Maybe Bool
    , countsConflictTips :: Int
    , countsTooLarge :: Maybe [Id 'KTx]
    -- ^ 大きすぎて他の端末へ送れない記録（9.11.5）
    }
    deriving stock (Eq, Show)


-- | 他の端末の Manifest のうち、未同期の見積りに使う部分。
data ManifestSummary = ManifestSummary {
    summaryTips :: [Id 'KTx]
    , summaryTxCount :: Int
    }
    deriving stock (Eq, Show)


{- | 未同期の件数（確定値）と、その下限。

自端末の Tx 数と ID、組織があるか、他の現役端末ごとの Manifest（なければ 'Nothing'）
を受け取る。相手の末端がすべて自端末にあり、Tx 数も同じなら、相手の祖先集合は
自端末の集合と一致する（末端の祖先は自端末に閉じ、要素数が同じため）。
それ以外では、件数の差と、相手の末端が自端末にないことから言える下限だけを返す。
同じ Tx が複数の相手に欠けていても二重に数えないため、下限は相手ごとの最大値。
-}
estimateUnsynced :: Int -> [Id 'KTx] -> Bool -> [Maybe ManifestSummary] -> (Maybe Int, Int)
estimateUnsynced localCount localIds hasOrganization summaries
    | not hasOrganization = (Nothing, 0)
    | null summaries = (Just 0, 0)
    | all sameSet summaries = (Just 0, 0)
    | otherwise = (Nothing, maximum (0 : map lowerBound summaries))
    where
        sameSet = \case
            Just summary ->
                summaryTxCount summary == localCount
                    && all (`elem` localIds) (summaryTips summary)
            Nothing -> False
        lowerBound = \case
            Nothing -> 0
            Just summary ->
                max
                    (abs (summaryTxCount summary - localCount))
                    (if any (`notElem` localIds) (summaryTips summary) then 1 else 0)
