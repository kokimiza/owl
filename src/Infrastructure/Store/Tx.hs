{-# LANGUAGE MultiWayIf #-}

{- | Canonical Store の Tx の追記と読込（設計書 9.3〜9.6）。

書込（'appendTx'、9.5.1）：

1. @.owl/lock/@ を作成する。既にあれば 'Locked'
2. 正本を読み直し、判断に使った状態の末端と一致することを確かめる（不一致なら 'Stale'）。完全性の問題があれば 'Unhealthy'
3. Tx の body を作り（親は Tx ID と 'TxDigest' の組）、Envelope に包んで一時ファイルに書き、ディスクへ同期する
4. @store/objects/@ へ名前を変える ＝ 確定
5. 新しい Manifest（@seq + 1@、末端を更新）を一時ファイルに書き、ディスクへ同期し、名前を変える。
   @manifest-seen.toml@ の自端末の値を更新する
6. ロックを解除する（例外でも必ず）

読込（'loadBook'、9.6.1）：正本の様子（オブジェクトの一覧・自端末の Manifest と受け入れた番号の記録のバイト列）を取る →
@owl.toml@ → 一覧のオブジェクトの Envelope と body（正規化・版）→ 様子のバイト列の Manifest →
目録の照合（9.4.2）→ 親の 'TxDigest' の照合 → 線形化 → 再生 → もう一度様子を取り、読む前と同じときだけ結果を採る
（違えば読み直す。'StoreSnapshot'）。

検証の証明（9.13.1、'Infrastructure.Store.AttestationCache'）：この端末が検証したオブジェクトは、ファイルのバイト列が
同じなら署名と正規形の検証を省いて復号だけする。TxDigest は毎回バイト列から計算し、状態は毎回全件を再生して作る。
-}
module Infrastructure.Store.Tx
    ( StoreError (..)
    , StoreReason (..)
    , IntegrityProblem (..)
    , LockOwner (..)
    , StoredBook (..)
    , StoredTx (..)
    , LoadReport (..)
    , appendTx
    , appendTxWithProofs
    , appendMigratedTx
    , appendKnown
    , StoreSnapshot
    , storedObjectFiles
    , packStored
    , storedManifestBytes
    , withConsistentBook
    , loadBook
    , loadBookFull
    , storedTips
    , storedHistory
    , unreadableHistory
    , attestedTx
    , isCanonicalTx
    , challengeValue
    , pendingErasures
    , heldErasures
    , readyErasures
    , PendingRedaction (..)
    , pendingRedactionsOf
    , eraseDeclared
    , eraseReadyLocked
    , eraseDeclaredLocked
    , unlock
    , loadLock
    )
where

import Infrastructure.Store.Layout
import Infrastructure.Store.Tx.Append
import Infrastructure.Store.Tx.Assemble
import Infrastructure.Store.Tx.Erase
import Infrastructure.Store.Tx.Load
import Infrastructure.Store.Tx.Observation
import Infrastructure.Store.Tx.Stored

