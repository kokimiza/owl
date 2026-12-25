-- | テーマごとの色（設計書 11.7）。
module Interface.View.Theme.Palette
    ( Palette (..)
    , rgb
    , paletteFor
    , moodColour
    )
where

import Graphics.Vty qualified as Vty

import Interface.Preferences (Theme (..))
import Interface.Presenter.Network.Pulse (Mood (..))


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
