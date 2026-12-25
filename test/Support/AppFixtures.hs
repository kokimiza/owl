{- | アプリケーション層のテスト用の文脈と帳簿。識別子と時刻は決定論的に与える（設計書 10.3）。

識別子の供給は、呼び出しごとの違いが UUID の上位にしか出ないため、短縮 ID（末尾 8 桁）が
わざと衝突する。応答の表示形式と短縮 ID の解決が衝突を正しく扱うことを常に検証できる。
-}
module Support.AppFixtures
    ( module Support.AppFixtures.Asset
    , module Support.AppFixtures.Book
    , module Support.AppFixtures.Decision
    , module Support.AppFixtures.Env
    , module Support.AppFixtures.Statement
    , module Support.AppFixtures.Transaction
    )
where

import Support.AppFixtures.Asset
import Support.AppFixtures.Book
import Support.AppFixtures.Decision
import Support.AppFixtures.Env
import Support.AppFixtures.Statement
import Support.AppFixtures.Transaction

