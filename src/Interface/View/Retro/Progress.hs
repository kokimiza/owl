-- | 進み具合の割合とスピナー（設計書 11.5）。
module Interface.View.Retro.Progress
    ( meterRatio
    , spinnerFrame
    , spinner
    )
where

import Brick.Types (Widget (..))
import Brick.Widgets.Core (txt, withAttr)
import Data.Text (Text)

import Interface.Catalog.Retro
import Interface.View.Theme (progressAttr)


-- | 割合を 0..1 に収める。全体が 0 以下なら 0（不明を完了にしない）。
meterRatio :: Int -> Int -> Float
meterRatio done total
    | total <= 0 = 0
    | otherwise = max 0 (min 1 (fromIntegral done / fromIntegral total))


-- | 処理中のコマ。負のコマでも回る。
spinnerFrame :: Int -> Text
spinnerFrame frame = case drop (frame `mod` length spinnerFrames) spinnerFrames of
    glyph : _ -> glyph
    [] -> emptyMark


spinner :: Int -> Widget n
spinner = withAttr progressAttr . txt . spinnerFrame
