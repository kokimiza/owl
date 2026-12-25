-- | View：画面の最上行。左に今いる画面までの道筋（最後が今の画面）、右に記録の主体と owl の版、下に罫線（仮想帳簿ならその札）。
module Interface.View.Header
    ( drawHeader
    , belowHeader
    , HeaderLine (..)
    , fitHeader
    )
where

import Brick.Types (Location (..), Size (..), Widget (..), availWidth, getContext, render)
import Brick.Widgets.Core
    ( Padding (..)
    , hBox
    , padLeft
    , textWidth
    , translateLayer
    , txt
    , vBox
    , vLimit
    , withAttr
    )
import Data.List (find, intersperse)
import Data.Maybe (fromMaybe)
import Data.Text (Text)

import Data.Text qualified as T

import Interface.Catalog.Retro (badgeClose, badgeOpen, ellipsisText)
import Interface.Preferences (Theme)
import Interface.View.Name (Name)
import Interface.View.Retro (badge, divider, fitText)
import Interface.View.Theme (borderStyleFor, helpAttr)


{- | 区切り・道筋（最初が出発点、今の画面は札）・記録の主体・版の札と、テーマの罫線。仮想帳簿の札（@mark@）は、道筋にも主体にも幅を譲らないよう、
罫線の行の先頭に置く（MG17）。
-}
drawHeader :: Theme -> Text -> [Text] -> Text -> Text -> Maybe Text -> Widget Name
drawHeader theme separator crumbs subject version mark =
    vBox
        [ Widget Greedy Fixed $ do
            c <- getContext
            let
                line = fitHeader (availWidth c) separator crumbs subject version
            render $
                hBox
                    ( intersperse (withAttr helpAttr (txt separator)) (marked (headerCrumbs line))
                        <> [padLeft Max (hBox (txt (headerSubject line) : foldMap versionBadge (headerVersion line)))]
                    )
        , maybe rule (\shown -> vLimit 1 (hBox [badge shown, rule])) mark
        ]
    where
        rule = divider (borderStyleFor theme)
        versionBadge shown = [txt separator, badge shown]
        marked = \case
            [] -> []
            [current] -> [badge current]
            c : cs -> withAttr helpAttr (txt c) : marked cs


-- | 最上行に出すもの。
data HeaderLine = HeaderLine {
    headerCrumbs :: [Text]
    , headerSubject :: Text
    , headerVersion :: Maybe Text
    }
    deriving stock (Eq, Show)


{- | 幅に収まる最上行を選ぶ。今の画面と、記録の主体（本人確認の有無を含む）を最後まで残し、
版、途中の道筋（近い側から残す）の順に省く。それでも収まらなければ主体を切り詰める。
-}
fitHeader :: Int -> Text -> [Text] -> Text -> Text -> HeaderLine
fitHeader width separator crumbs subject version =
    fromMaybe (HeaderLine current shortened Nothing) (find fits candidates)
    where
        candidates =
            HeaderLine crumbs subject (Just version)
                : [HeaderLine trail subject Nothing | trail <- crumbs : shorterTrails]
        shorterTrails = [ellipsisText : drop n crumbs | n <- [1 .. length crumbs - 1]] <> [current]
        current = drop (length crumbs - 1) crumbs
        shortened = T.stripEnd (fitText (max 0 (width - gap - trailWidth current)) False subject)
        fits line =
            trailWidth (headerCrumbs line)
                + gap
                + textWidth (headerSubject line)
                + maybe 0 (\shown -> textWidth separator + badgeWidth shown) (headerVersion line)
                <= width
        gap = 1
        trailWidth trail =
            sum (map textWidth trail)
                + textWidth separator * max 0 (length trail - 1)
                + (if null trail then 0 else badgeWidth T.empty)
        badgeWidth label = textWidth badgeOpen + 2 + textWidth label + textWidth badgeClose


-- | 画面の左上を原点とするレイヤーを、最上行の下へずらす。
belowHeader :: Widget n -> Widget n
belowHeader = translateLayer (Location (0, 2))
