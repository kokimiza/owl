-- | 帳簿と原本への操作をプレゼンテーション層に公開する。
module Infrastructure.OpenBook (module Infrastructure.OpenBook.Session, module Infrastructure.Originals) where

import Infrastructure.OpenBook.Session
import Infrastructure.Originals


-- Session は保存先に依存する操作からも使うため、再公開はこの入口だけで行う。
