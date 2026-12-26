-- | 由来を辿れない部分
module Query.Traceability.Gap
    ( Gap (..)
    )
where

import Domain.Management.Tags (Occurrence)
import Domain.Shared.Id (Id, Kind (..))
import Domain.Shared.Money (Money (..))
import Domain.Shared.Reason (Reason)
import Query.Traceability.Node

import Domain.Evidence qualified as Evidence


-- | 根拠を辿れない不足（FR-TRC-025）。不足と、調査して存在しない宣言とを区別する。
data Gap
    = -- | 判断のない仕訳（手動仕訳・開始残高で参照もない）
      NoDecision
    | -- | 定期取引の発生回から作った仕訳で、判断の記録がない（6.24.3）
      RecurrenceWithoutDecision Occurrence
    | -- | 契約の返済予定から作った仕訳で、判断の記録がない（6.34.3）
      ScheduleWithoutDecision (Id 'KContract)
    | -- | 事実のない判断
      NoFact
    | -- | 適用した方針が記録されていない、または方針の版が見つからない
      NoPolicy
    | -- | 測定・見積りの判断に計算過程がない（FR-TRC-014）
      NoCalculation
    | -- | 証憑未登録（未調査）
      EvidenceMissing
    | -- | 証憑が存在しない理由の宣言（未入手・紛失・取得不能・不要・法令上の例外）
      EvidenceWaived Evidence.WaiverKind Reason
    | EvidenceFileMissing
    | EvidenceFileAltered
    | -- | 原本の所在・ハッシュを確認していない（過去の確認を現在の状態としない）
      EvidenceNotChecked
    | DanglingReferenceGap NodeRef
    | -- | 状態だけから構築したため記録 Tx が分からない
      TxUnknown
    | -- | 表示行の金額のうち構成要素と影響額で説明できない部分
      UnexplainedAmount Money
    | -- | 報告書の寄与明細を計算し直せないか、確定したときの要約と合わない（6.12.5）
      ContributionsNotReproduced
    deriving stock (Eq, Ord, Show)
