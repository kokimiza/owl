-- | 帳簿と原本への操作をプレゼンテーション層に公開する。
module Infrastructure.OpenBook
    ( module Infrastructure.OpenBook.Peers
    , module Infrastructure.OpenBook.Session
    , module Infrastructure.Originals
    , module Infrastructure.Sync.Control
    )
where

import Infrastructure.OpenBook.Peers
import Infrastructure.OpenBook.Session
import Infrastructure.Originals
import Infrastructure.Sync.Control (SyncFailure (..), startSync, stopSync, syncBook, syncReport)


-- Session は保存先に依存する操作からも使うため、再公開はこの入口だけで行う。
