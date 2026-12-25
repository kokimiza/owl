{- | 費用配賦の説明（設計書 6.24.6、FR-MGT-006）。

配賦額だけでなく、規則名と版・適用期間・配賦元科目と金額・基準の
種類と単位・基準値の出典と測定時点・丸める前の値・端数の配分先・
合計が配賦元に一致すること（MG14）・構成比を示す。配賦先は生の
割当（'LineTags'）ではなく部門・拠点・分析軸の名前で示す。

基準値が帳簿に記録されていない種類（面積・人数・作業時間・任意）は、
記録済みの配賦仕訳があればその金額を示し、なければ金額を作らず
不足を警告する。売上高基準は当月の部門別売上実績から導出し、
出典が帳簿であることを明示する。
-}
module Query.AllocationView
    ( AllocationReport (..)
    , AllocationRow (..)
    , AllocationWarning (..)
    , BasisUnit (..)
    , basisUnitOf
    , allocationReport
    , allocationPreview
    , tagsLabel
    )
where

import Query.AllocationView.Preview
import Query.AllocationView.Report

