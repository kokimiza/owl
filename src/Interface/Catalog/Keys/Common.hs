-- | 文言：画面に共通するキーと、案内の書き方。
module Interface.Catalog.Keys.Common
    ( masterKey
    , explainKey
    , hintParts
    , keyName
    , isSubmitKey
    )
where

import Brick.Keybindings (Binding, bind, ctrl, ppBinding)
import Data.Containers.ListUtils (nubOrd)
import Data.List (partition)
import Data.Text (Text)

import Data.Text qualified as T
import Graphics.Vty qualified as Vty


masterKey :: Binding
masterKey = bind 'm'


-- | 選んだ記録の説明を開くキー（どの一覧でも同じ）。
explainKey :: Binding
explainKey = bind 'x'


{- | 下部の案内：キー（複数なら @/@ で区切る）と説明の組。
狭い端末では後ろから省くので、残りの操作を調べられるヘルプを先頭に置く。
-}
hintParts :: [([Binding], Text)] -> [Text]
hintParts hints = map part (forHelp <> others)
    where
        (forHelp, others) = partition ((bind '?' `elem`) . fst) hints
        part (bs, d) = T.intercalate "/" (nubOrd (map keyName bs)) <> " " <> d


-- | 矢印のキーは記号で、それ以外は Brick の表記で示す。
keyName :: Binding -> Text
keyName b
    | b == bind Vty.KUp = "↑"
    | b == bind Vty.KDown = "↓"
    | b == bind Vty.KLeft = "←"
    | b == bind Vty.KRight = "→"
    | b == ctrl ' ' || b == ctrl '@' = "Ctrl+Space"
    | otherwise = ppBinding b


-- | 送信・適用のキー（Ctrl+S）。Enter は IME の変換確定と衝突するため使わない。
isSubmitKey :: Vty.Key -> [Vty.Modifier] -> Bool
isSubmitKey key mods = key == Vty.KChar 's' && mods == [Vty.MCtrl]
