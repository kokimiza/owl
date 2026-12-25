{- | 文言：画面ごとの既定のキーと操作の説明（設計書 11.7）。下部の案内の書式も持つ。
文言の正本は @messages/keys/@ の JSON 定義。

マスタ画面を開く @m@ は、文字を入力する画面（入力欄）を除くすべての画面で受け付ける。
-}
module Interface.Catalog.Keys
    ( module Interface.Catalog.Keys.Common
    , module Interface.Catalog.Keys.Browse
    , module Interface.Catalog.Keys.Input
    , module Interface.Catalog.Keys.Help
    )
where

import Interface.Catalog.Keys.Browse
import Interface.Catalog.Keys.Common
import Interface.Catalog.Keys.Help
import Interface.Catalog.Keys.Input

