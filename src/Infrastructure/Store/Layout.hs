{- | 帳簿ディレクトリの配置（設計書 9.1.1）と、保存の共通の手順：失敗の分類、書込の排他（9.5.1 の 1・7）、
一時ファイルを経た原子的で永続的な書込（9.5.1 の 3〜6）。

@
\<book\>/
  owl.toml                               帳簿の識別（'Infrastructure.Store.Identity'）
  store/objects/\<先頭2文字\>/\<id\>.owl     保存オブジェクト（'Infrastructure.Store.Object'）。追記のみ
  store/packs/\<id\>.owlpack               オブジェクトをまとめたもの（'Infrastructure.Store.Pack'）
  store/manifests/\<peer\>.owl             端末ごとの最新の Manifest（'Infrastructure.Store.Manifest'）
  .owl/lock/owner.json                   書込の排他と、その保持者
  .owl/tmp/                              書込の一時ファイル（中断で残れば 'leftovers'）
  .owl/state/manifest-seen.toml          各端末について最後に受け入れた Manifest の番号
  .owl/state/sync-status.json            同期のプロセスの最後の状態（'Infrastructure.Sync.Control'）
  .owl/sandbox/                          仮想帳簿（'Infrastructure.Lineage.Sandbox'）。正本に含めず、同期しない
  .owl/run/                              動いている同期のプロセスのロックと停止の要求
@
-}
module Infrastructure.Store.Layout
    ( StoreError (..)
    , StoreReason (..)
    , detailReason
    , unreadableObject
    , IntegrityProblem (..)
    , LockOwner (..)
    , storeDir
    , objectsDir
    , packsDir
    , manifestsDir
    , localDir
    , lockDir
    , stateDir
    , runDir
    , cacheDir
    , sandboxesDir
    , guarded
    , withLock
    , unlock
    , loadLock
    , syncFile
    , syncTree
    , renameDirectoryDurably
    , renameDurably
    , syncDirectory
    , writeDurably
    , leftovers
    , readStrict
    , readAllResults
    , overAll
    )
where

import Infrastructure.Store.Layout.Failure
import Infrastructure.Store.Layout.File
import Infrastructure.Store.Layout.Lock
import Infrastructure.Store.Layout.Path

