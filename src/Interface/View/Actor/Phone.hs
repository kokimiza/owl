-- | View：サインインと承認の画面。今の画面に重ねる（設計書 11.7.4）。
module Interface.View.Actor.Phone
    ( drawPhone
    )
where

import Brick.Types (Widget)
import Brick.Widgets.Center (centerLayer, hCenter)
import Brick.Widgets.Core (hLimitPercent, modifyDefAttr, txt, vBox)

import Graphics.Vty qualified as Vty

import Interface.Preferences (Theme)
import Interface.Presenter.Actor.Phone (PhoneScreen (..))
import Interface.View.Name (Name)
import Interface.View.Retro (panel, wrappedText)
import Interface.View.Theme (borderStyleFor)


drawPhone :: Theme -> PhoneScreen -> Widget Name
drawPhone theme screen =
    centerLayer
        . hLimitPercent 95
        . panel (borderStyleFor theme) (phoneTitle screen)
        $ vBox
            ( [wrappedText (phoneStage screen), wrappedText (phoneHint screen)]
                <> [hCenter (qr image) | Just image <- [phoneQr screen]]
                <> map wrappedText (phoneLines screen)
            )
    where
        -- 進み具合と抜け方を先に置く。QR が収まらない低い端末でも、端末を広げることと Esc が分かる
        -- 明暗の逆転した QR は読めないカメラがあるので、テーマによらず白地に黒で描く
        qr = modifyDefAttr (const inkOnPaper) . txt
        inkOnPaper =
            Vty.defAttr
                `Vty.withForeColor` Vty.linearColor (0 :: Int) 0 0
                `Vty.withBackColor` Vty.linearColor (255 :: Int) 255 255
