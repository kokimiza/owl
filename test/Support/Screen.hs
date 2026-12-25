-- | 画面の部品を描いた結果を、行ごとの文字で確かめる。
module Support.Screen (screenLines, layeredLines) where

import Brick.Main (renderWidget)
import Brick.Types (Widget)
import Data.Foldable (toList)
import Data.Text (Text)
import Graphics.Vty (DisplayRegion)
import Graphics.Vty.PictureToSpans (displayOpsForPic)
import Graphics.Vty.Span (SpanOp (..))

import Data.Text qualified as T
import Data.Text.Lazy qualified as LT


-- | 幅と高さの端末に描いた行（末尾の空白を除く）。
screenLines :: Ord n => DisplayRegion -> Widget n -> [Text]
screenLines size widget = layeredLines size [widget]


-- | 層を重ねて描いた行（先頭が一番上）。
layeredLines :: Ord n => DisplayRegion -> [Widget n] -> [Text]
layeredLines size layers =
    [ T.stripEnd (foldMap spanText (toList row))
    | row <- toList (displayOpsForPic (renderWidget Nothing layers size) size)
    ]
    where
        spanText = \case
            TextSpan {textSpanText = content} -> LT.toStrict content
            Skip n -> T.replicate n " "
            RowEnd _ -> mempty
