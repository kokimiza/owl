{- | View の共通部分：表示の属性（色）。カラーテーマごとに組を決める（設計書 11.7.2）。

属性の名前は構成子から作り、文字列を書かない。
-}
module Interface.View.Theme
    ( attributes
    , borderStyleFor
    , badgeAttr
    , panelAttr
    , headingAttr
    , statusBarAttr
    , chipAttr
    , cursorAttr
    , emptyAttr
    , progressAttr
    , selectedAttr
    , succeededAttr
    , failedAttr
    , helpAttr
    , sectionAttr
    , tabAttr
    , pulseAttr
    , activityAttr
    )
where

import Brick.AttrMap (AttrMap, AttrName, attrMap, attrName)
import Brick.Util (fg, on)
import Brick.Widgets.Border (borderAttr)
import Brick.Widgets.Border.Style
    ( BorderStyle
    , ascii
    , unicode
    , unicodeBold
    , unicodeRounded
    )
import Brick.Widgets.Edit (editAttr, editFocusedAttr)
import Brick.Widgets.ProgressBar (progressCompleteAttr, progressIncompleteAttr)

import Graphics.Vty qualified as Vty

import Interface.Preferences (Theme (..))
import Interface.Presenter.Network.Pulse (Fade (..), Mood (..))


data Style
    = SelectedStyle
    | SucceededStyle
    | FailedStyle
    | HelpStyle
    | PulseStyle
    | ActivityStyle
    | SectionStyle
    | TabStyle
    | BadgeStyle
    | PanelStyle
    | HeadingStyle
    | StatusBarStyle
    | ChipStyle
    | CursorStyle
    | EmptyStyle
    | ProgressStyle
    deriving stock Show


styleAttr :: Style -> AttrName
styleAttr = attrName . show


selectedAttr, succeededAttr, failedAttr, helpAttr, activityAttr, sectionAttr, tabAttr :: AttrName
selectedAttr = styleAttr SelectedStyle
succeededAttr = styleAttr SucceededStyle
failedAttr = styleAttr FailedStyle
helpAttr = styleAttr HelpStyle


-- | 表の中の見出しの行（会計要素など）と、選んでいないタブ。
sectionAttr = styleAttr SectionStyle


tabAttr = styleAttr TabStyle


-- | 処理中の行：通信の行と見分けられるよう、地の色を付ける。
activityAttr = styleAttr ActivityStyle


badgeAttr
    , panelAttr
    , headingAttr
    , statusBarAttr
    , chipAttr
    , cursorAttr
    , emptyAttr
    , progressAttr
        :: AttrName
badgeAttr = styleAttr BadgeStyle
panelAttr = styleAttr PanelStyle
headingAttr = styleAttr HeadingStyle
statusBarAttr = styleAttr StatusBarStyle
chipAttr = styleAttr ChipStyle
cursorAttr = styleAttr CursorStyle
emptyAttr = styleAttr EmptyStyle
progressAttr = styleAttr ProgressStyle


-- | テーマごとの罫線。色を使わないテーマは ascii で引く（レトロは丸い罫線）。
borderStyleFor :: Theme -> BorderStyle
borderStyleFor = \case
    Amber -> unicodeBold
    Retro -> unicodeRounded
    Monochrome -> ascii
    _ -> unicode


-- | 通信の表示の行：調子ごとの色を、時間とともに暗い灰色へ落とす。
pulseAttr :: Mood -> Fade -> AttrName
pulseAttr m f = styleAttr PulseStyle <> attrName (show m) <> attrName (show f)


attributes :: Theme -> AttrMap
attributes theme =
    attrMap defaultAttr $
        [ (pulseAttr m f, pulse theme m f)
        | m <- [minBound .. maxBound]
        , f <- [minBound .. maxBound]
        ]
            <> base theme
    where
        defaultAttr = case paletteFor theme of
            Just p -> palFg p `on` palBg p
            Nothing -> Vty.defAttr


base :: Theme -> [(AttrName, Vty.Attr)]
base = \case
    Monochrome ->
        [ (selectedAttr, Vty.defAttr `Vty.withStyle` Vty.reverseVideo)
        , (succeededAttr, Vty.defAttr `Vty.withStyle` Vty.bold)
        , (failedAttr, Vty.defAttr `Vty.withStyle` Vty.bold `Vty.withStyle` Vty.underline)
        , (helpAttr, Vty.defAttr `Vty.withStyle` Vty.dim)
        , (sectionAttr, Vty.defAttr `Vty.withStyle` Vty.bold)
        , (tabAttr, Vty.defAttr `Vty.withStyle` Vty.dim)
        , (editAttr, Vty.defAttr `Vty.withStyle` Vty.underline)
        , (editFocusedAttr, Vty.defAttr `Vty.withStyle` Vty.reverseVideo)
        , (activityAttr, Vty.defAttr `Vty.withStyle` Vty.reverseVideo `Vty.withStyle` Vty.bold)
        , (badgeAttr, Vty.defAttr `Vty.withStyle` Vty.reverseVideo `Vty.withStyle` Vty.bold)
        , (panelAttr, Vty.defAttr `Vty.withStyle` Vty.bold)
        , (borderAttr, Vty.defAttr `Vty.withStyle` Vty.bold)
        , (headingAttr, Vty.defAttr `Vty.withStyle` Vty.bold `Vty.withStyle` Vty.underline)
        , (statusBarAttr, Vty.defAttr `Vty.withStyle` Vty.reverseVideo)
        , (chipAttr, Vty.defAttr `Vty.withStyle` Vty.bold `Vty.withStyle` Vty.underline)
        , (cursorAttr, Vty.defAttr `Vty.withStyle` Vty.bold)
        , (emptyAttr, Vty.defAttr `Vty.withStyle` Vty.dim `Vty.withStyle` Vty.italic)
        , (progressAttr, Vty.defAttr `Vty.withStyle` Vty.bold)
        , (progressCompleteAttr, Vty.defAttr `Vty.withStyle` Vty.reverseVideo)
        , (progressIncompleteAttr, Vty.defAttr `Vty.withStyle` Vty.dim)
        ]
    theme
        | Just p <- paletteFor theme ->
            paletteAttrs p
    theme ->
        [ (selectedAttr, Vty.black `on` accent)
        , (succeededAttr, fg (bright theme Good))
        , (failedAttr, fg (bright theme Bad))
        , (helpAttr, fg Vty.brightBlack)
        , (sectionAttr, fg accent `Vty.withStyle` Vty.bold)
        , (tabAttr, fg Vty.brightBlack)
        , (editAttr, Vty.white `on` Vty.brightBlack)
        , (editFocusedAttr, Vty.black `on` accent)
        , (activityAttr, (Vty.black `on` accent) `Vty.withStyle` Vty.bold)
        , (badgeAttr, (Vty.black `on` badgeColour theme) `Vty.withStyle` Vty.bold)
        , (panelAttr, fg (panelColour theme))
        , (borderAttr, fg (panelColour theme))
        , (headingAttr, fg (bright theme Good) `Vty.withStyle` Vty.bold)
        , (statusBarAttr, (Vty.black `on` panelColour theme) `Vty.withStyle` Vty.bold)
        , (chipAttr, (Vty.black `on` badgeColour theme) `Vty.withStyle` Vty.bold)
        , (cursorAttr, fg (bright theme Good) `Vty.withStyle` Vty.bold)
        , (emptyAttr, fg Vty.brightBlack `Vty.withStyle` Vty.italic)
        , (progressAttr, fg (bright theme Good))
        , (progressCompleteAttr, fg (bright theme Good))
        , (progressIncompleteAttr, fg Vty.brightBlack)
        ]
        where
            accent = bright theme Calm


pulse :: Theme -> Mood -> Fade -> Vty.Attr
pulse theme
    | Just p <- paletteFor theme = \m -> \case
        Fresh -> moodColour p m `on` palBg p `Vty.withStyle` Vty.bold
        Settled -> moodColour p m `on` palBg p
        Fading -> palMuted p `on` palBg p
        Faint -> palMuted p `on` palBg p `Vty.withStyle` Vty.dim
pulse theme = case theme of
    Monochrome -> \_ -> \case
        Fresh -> Vty.defAttr `Vty.withStyle` Vty.bold
        Settled -> Vty.defAttr
        Fading -> Vty.defAttr `Vty.withStyle` Vty.dim
        Faint -> Vty.defAttr `Vty.withStyle` Vty.dim
    t -> \m -> \case
        Fresh -> fg (bright t m) `Vty.withStyle` Vty.bold
        Settled -> fg (normal t m)
        Fading -> fg Vty.brightBlack
        Faint -> fg Vty.brightBlack `Vty.withStyle` Vty.dim


-- | 調子ごとの明るい色と、落ち着いた色。
bright, normal :: Theme -> Mood -> Vty.Color
bright theme = \case
    Good -> case theme of
        Amber -> Vty.brightYellow
        Retro -> Vty.brightYellow
        _ -> Vty.brightGreen
    Bad -> Vty.brightRed
    Calm -> case theme of
        Business -> Vty.brightBlue
        Amber -> Vty.yellow
        Retro -> Vty.brightMagenta
        _ -> Vty.brightCyan
normal theme = \case
    Good -> case theme of
        Amber -> Vty.yellow
        Retro -> Vty.yellow
        _ -> Vty.green
    Bad -> Vty.red
    Calm -> case theme of
        Business -> Vty.blue
        Amber -> Vty.brightBlack
        Retro -> Vty.magenta
        _ -> Vty.cyan


-- | 札とキーの地の色（レトロはシアン）。
badgeColour :: Theme -> Vty.Color
badgeColour = \case
    Business -> Vty.brightWhite
    Retro -> Vty.brightCyan
    Amber -> Vty.brightYellow
    _ -> Vty.brightGreen


-- | パネルの罫線とステータスバーの色（レトロはマゼンタ）。
panelColour :: Theme -> Vty.Color
panelColour = \case
    Business -> Vty.blue
    Retro -> Vty.brightMagenta
    Amber -> Vty.yellow
    _ -> Vty.green


-- | 色の組で決めるテーマのパレット。背景・前景・強調を核に、罫線・選択・警告などを派生させる。
data Palette = Palette {
    palBg :: Vty.Color
    , palFg :: Vty.Color
    , palAccent :: Vty.Color
    , palOnAccent :: Vty.Color
    , palPanel :: Vty.Color
    , palBadgeBg :: Vty.Color
    , palBadgeFg :: Vty.Color
    , palMuted :: Vty.Color
    , palGood :: Vty.Color
    , palBad :: Vty.Color
    }


rgb :: Int -> Int -> Int -> Vty.Color
rgb r g b = Vty.RGBColor (fromIntegral r) (fromIntegral g) (fromIntegral b)


paletteFor :: Theme -> Maybe Palette
paletteFor = \case
    -- 青 #0057FF / 白 #F8F7F4
    CobaltPaper ->
        Just
            Palette {
                palBg = rgb 0xF8 0xF7 0xF4
                , palFg = rgb 0x1A 0x23 0x33
                , palAccent = rgb 0x00 0x57 0xFF
                , palOnAccent = rgb 0xFF 0xFF 0xFF
                , palPanel = rgb 0x00 0x57 0xFF
                , palBadgeBg = rgb 0xDC 0xE8 0xFF
                , palBadgeFg = rgb 0x00 0x3D 0xB3
                , palMuted = rgb 0x5A 0x65 0x77
                , palGood = rgb 0x0B 0x7A 0x43
                , palBad = rgb 0xC2 0x18 0x3A
                }
    -- 青 #243B8F / 白 #FFF0C9
    IndigoCream ->
        Just
            Palette {
                palBg = rgb 0xFF 0xF0 0xC9
                , palFg = rgb 0x24 0x3B 0x8F
                , palAccent = rgb 0x24 0x3B 0x8F
                , palOnAccent = rgb 0xFF 0xF0 0xC9
                , palPanel = rgb 0x24 0x3B 0x8F
                , palBadgeBg = rgb 0xFF 0xE2 0x9A
                , palBadgeFg = rgb 0x24 0x3B 0x8F
                , palMuted = rgb 0x6B 0x6A 0x55
                , palGood = rgb 0x1E 0x7A 0x46
                , palBad = rgb 0xB4 0x23 0x3A
                }
    -- 紫 #6A00F4 / アプリコット #FFD6A5
    VioletApricot ->
        Just
            Palette {
                palBg = rgb 0xFF 0xD6 0xA5
                , palFg = rgb 0x2E 0x10 0x65
                , palAccent = rgb 0x6A 0x00 0xF4
                , palOnAccent = rgb 0xFF 0xD6 0xA5
                , palPanel = rgb 0x6A 0x00 0xF4
                , palBadgeBg = rgb 0xFF 0xE8 0xCC
                , palBadgeFg = rgb 0x4A 0x00 0xB0
                , palMuted = rgb 0x7A 0x5A 0x44
                , palGood = rgb 0x14 0x7A 0x3D
                , palBad = rgb 0xC2 0x18 0x3A
                }
    -- 桃 #FF4696 / 黒 #1E1033
    PinkNoir ->
        Just
            Palette {
                palBg = rgb 0x1E 0x10 0x33
                , palFg = rgb 0xF5 0xEA 0xF2
                , palAccent = rgb 0xFF 0x46 0x96
                , palOnAccent = rgb 0x1E 0x10 0x33
                , palPanel = rgb 0xFF 0x7A 0xB3
                , palBadgeBg = rgb 0x3A 0x1C 0x5C
                , palBadgeFg = rgb 0xFF 0x9E 0xC4
                , palMuted = rgb 0xB8 0xA6 0xC9
                , palGood = rgb 0x3D 0xDB 0xA0
                , palBad = rgb 0xFF 0x5C 0x5C
                }
    -- ライム #B6FF2E / 黒 #23262F
    LimeCircuit ->
        Just
            Palette {
                palBg = rgb 0x23 0x26 0x2F
                , palFg = rgb 0xE8 0xF5 0xD6
                , palAccent = rgb 0xB6 0xFF 0x2E
                , palOnAccent = rgb 0x23 0x26 0x2F
                , palPanel = rgb 0x8F 0xE3 0x1E
                , palBadgeBg = rgb 0x34 0x3A 0x45
                , palBadgeFg = rgb 0xB6 0xFF 0x2E
                , palMuted = rgb 0x9A 0xA3 0xB2
                , palGood = rgb 0xB6 0xFF 0x2E
                , palBad = rgb 0xFF 0x6B 0x6B
                }
    -- エメラルド #064E3B / 白 #F8E7C9
    EmeraldIvory ->
        Just
            Palette {
                palBg = rgb 0xF8 0xE7 0xC9
                , palFg = rgb 0x06 0x4E 0x3B
                , palAccent = rgb 0x06 0x4E 0x3B
                , palOnAccent = rgb 0xF8 0xE7 0xC9
                , palPanel = rgb 0x06 0x4E 0x3B
                , palBadgeBg = rgb 0xD9 0xEB 0xDD
                , palBadgeFg = rgb 0x06 0x4E 0x3B
                , palMuted = rgb 0x6E 0x6A 0x58
                , palGood = rgb 0x0B 0x7A 0x43
                , palBad = rgb 0xB4 0x23 0x3A
                }
    -- 黄 #FFF275 / 藍 #3A0CA3
    LemonIndigo ->
        Just
            Palette {
                palBg = rgb 0x3A 0x0C 0xA3
                , palFg = rgb 0xFF 0xF6 0xC9
                , palAccent = rgb 0xFF 0xF2 0x75
                , palOnAccent = rgb 0x3A 0x0C 0xA3
                , palPanel = rgb 0xB7 0x9C 0xFF
                , palBadgeBg = rgb 0x4A 0x1B 0xC0
                , palBadgeFg = rgb 0xFF 0xF2 0x75
                , palMuted = rgb 0xCF 0xC4 0xF5
                , palGood = rgb 0x7C 0xFF 0xB2
                , palBad = rgb 0xFF 0x7A 0x90
                }
    -- 赤 #C2185B / 白 #E0F2FE
    RaspberrySky ->
        Just
            Palette {
                palBg = rgb 0xE0 0xF2 0xFE
                , palFg = rgb 0x4A 0x0E 0x2E
                , palAccent = rgb 0xC2 0x18 0x5B
                , palOnAccent = rgb 0xFF 0xFF 0xFF
                , palPanel = rgb 0xC2 0x18 0x5B
                , palBadgeBg = rgb 0xFC 0xE4 0xF1
                , palBadgeFg = rgb 0x8E 0x0E 0x42
                , palMuted = rgb 0x5A 0x6B 0x7A
                , palGood = rgb 0x0B 0x7A 0x43
                , palBad = rgb 0xD3 0x2F 0x2F
                }
    -- 翠 #8FFFE0 / 黒 #03313A
    MintAbyss ->
        Just
            Palette {
                palBg = rgb 0x03 0x31 0x3A
                , palFg = rgb 0xE6 0xFF 0xFA
                , palAccent = rgb 0x8F 0xFF 0xE0
                , palOnAccent = rgb 0x03 0x31 0x3A
                , palPanel = rgb 0x2E 0xC4 0xB6
                , palBadgeBg = rgb 0x0A 0x4A 0x57
                , palBadgeFg = rgb 0x8F 0xFF 0xE0
                , palMuted = rgb 0x9F 0xC5 0xCC
                , palGood = rgb 0x8F 0xFF 0xE0
                , palBad = rgb 0xFF 0x7A 0x90
                }
    -- パーム緑 #1F6F43 / 銀 #C0C6CE（背景は銀を明るく派生）
    PalmSilver ->
        Just
            Palette {
                palBg = rgb 0xE8 0xEB 0xEF
                , palFg = rgb 0x14 0x34 0x2B
                , palAccent = rgb 0x1F 0x6F 0x43
                , palOnAccent = rgb 0xFF 0xFF 0xFF
                , palPanel = rgb 0x1F 0x6F 0x43
                , palBadgeBg = rgb 0xC0 0xC6 0xCE
                , palBadgeFg = rgb 0x14 0x34 0x2B
                , palMuted = rgb 0x5F 0x6B 0x76
                , palGood = rgb 0x1F 0x7A 0x3D
                , palBad = rgb 0xB4 0x23 0x3A
                }
    _ -> Nothing


moodColour :: Palette -> Mood -> Vty.Color
moodColour p = \case
    Good -> palGood p
    Bad -> palBad p
    Calm -> palAccent p


paletteAttrs :: Palette -> [(AttrName, Vty.Attr)]
paletteAttrs p =
    [ (selectedAttr, palOnAccent p `on` palAccent p)
    , (succeededAttr, palGood p `on` palBg p)
    , (failedAttr, palBad p `on` palBg p)
    , (helpAttr, palMuted p `on` palBg p)
    , (sectionAttr, palPanel p `on` palBg p `Vty.withStyle` Vty.bold)
    , (tabAttr, palMuted p `on` palBg p)
    , (editAttr, palFg p `on` palBadgeBg p)
    , (editFocusedAttr, palOnAccent p `on` palAccent p)
    , (activityAttr, palOnAccent p `on` palAccent p `Vty.withStyle` Vty.bold)
    , (badgeAttr, palBadgeFg p `on` palBadgeBg p `Vty.withStyle` Vty.bold)
    , (panelAttr, palPanel p `on` palBg p)
    , (borderAttr, palPanel p `on` palBg p)
    , (headingAttr, palPanel p `on` palBg p `Vty.withStyle` Vty.bold)
    , (statusBarAttr, palOnAccent p `on` palAccent p `Vty.withStyle` Vty.bold)
    , (chipAttr, palBadgeFg p `on` palBadgeBg p `Vty.withStyle` Vty.bold)
    , (cursorAttr, palAccent p `on` palBg p `Vty.withStyle` Vty.bold)
    , (emptyAttr, palMuted p `on` palBg p `Vty.withStyle` Vty.italic)
    , (progressAttr, palGood p `on` palBg p)
    , (progressCompleteAttr, palGood p `on` palBg p)
    , (progressIncompleteAttr, palMuted p `on` palBg p)
    ]
