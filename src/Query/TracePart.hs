{- | 会計グラフの射影が読む状態の部分と、Tx が変えた範囲（設計書 6.13.1）。

関係・ノードのグループは帳簿の状態（'BookState'）を受け取らず、ここの読み取り（'Reads'）で頼んだ記録だけを受け取る。
グループが読む部分の一覧は、読み取りそのものから取り出す（'groupOf'）。宣言を別に書かないので、漏れない。
'Source' の構成子は公開しない。部分の名前と、状態からの取り出し方の対応は、このモジュールの 'Source' の値だけが持つ。
-}
module Query.TracePart
    ( -- * 部分
      Part (..)
    , allParts
    , Source
    , Group
    , groupOf
    , groupParts
    , buildGroup

      -- * 変えた範囲
    , ItemScope
    , everything
    , changesOf
    , partsChangedBy

      -- * 範囲の中の記録
    , changedEvidence
    , unregisteredSuccessors
    , changedEvidenceLinks
    , changedObservations
    , changedImports
    , changedFacts
    , changedFactLinks
    , changedPolicies
    , changedDecisions
    , changedEntries
    , changedClearings
    , changedReconciliations
    , allReconciliations
    , PairedLine (..)
    , changedPairs
    , changedReports
    , contributionsInScope
    , changedResources
    , allCloses
    , allAssessments
    , allAccounts
    , allOffices
    , allCounterparties
    , allTemplates
    )
where

import Query.TracePart.Book
import Query.TracePart.Change
import Query.TracePart.Record
import Query.TracePart.Scope
import Query.TracePart.Source

