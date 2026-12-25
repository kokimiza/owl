-- | 表示幅（全角は 2 桁）に合わせた切り詰めと折り返し（設計書 11.5）。
module Interface.View.Retro.Text
    ( fitText
    , wrappedText
    , wrapLine
    )
where

import Brick.Types (Size (..), Widget (..), availWidth, getContext, render)
import Brick.Widgets.Core (textWidth, txt, vBox)
import Data.Text (Text)

import Data.Text qualified as T

import Interface.Catalog.Retro


{- | 表示幅（全角は 2 桁）で切り詰め、不足分を空白で埋める。
全角文字の途中で切らない。切り詰めたときは省略記号を付ける。
-}
fitText :: Int -> Bool -> Text -> Text
fitText width rightAligned value
    | width <= 0 = mempty
    | textWidth value <= width = pad value
    | otherwise = pad truncated
    where
        room = max 0 (width - textWidth ellipsisText)
        truncated = takeWidth room value <> ellipsisText
        takeWidth _ rest
            | T.null rest = mempty
        takeWidth remaining rest = case T.uncons rest of
            Nothing -> mempty
            Just (ch, rest')
                | textWidth (T.singleton ch) <= remaining ->
                    T.singleton ch <> takeWidth (remaining - textWidth (T.singleton ch)) rest'
                | otherwise -> mempty
        pad text =
            let
                spaces = T.replicate (max 0 (width - textWidth text)) spaceText
            in
                if rightAligned then spaces <> text else text <> spaces


-- | 画面の幅で折り返す文（全角幅で割る）。
wrappedText :: Text -> Widget n
wrappedText line = Widget Greedy Fixed $ do
    c <- getContext
    render (vBox (map txt (wrapLine (availWidth c) line)))


-- | 表示幅 @width@ で行を割る（全角は 2 桁）。幅が 1 以下なら割らない。
wrapLine :: Int -> Text -> [Text]
wrapLine width line
    | width <= 1 = [line]
    | otherwise = go 0 [] line
    where
        go _ acc rest
            | T.null rest = [T.pack (reverse acc)]
        go used acc rest = case T.uncons rest of
            Nothing -> [T.pack (reverse acc)]
            Just (ch, rest')
                | used > 0 && used + charWidth > width ->
                    T.pack (reverse acc) : go 0 [] rest
                | otherwise -> go (used + charWidth) (ch : acc) rest'
                where
                    charWidth = textWidth (T.singleton ch)
