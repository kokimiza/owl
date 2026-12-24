-- | View：サインインと承認の画面（設計書 11.7.4）。
module Interface.View.Actor.PhoneSpec (spec) where

import Brick.Main (renderWidget)
import Data.Foldable (for_, toList)
import Data.Text (Text)
import Graphics.Vty.PictureToSpans (displayOpsForPic)
import Graphics.Vty.Span (SpanOp (..))
import Test.Hspec

import Data.Text qualified as T
import Data.Text.Lazy qualified as TL

import Infrastructure.OpenBook (PhoneStep (..))
import Interface.Catalog.Language (Language (..))
import Interface.Preferences (Theme (..))
import Interface.Presenter.Actor.Phone
import Interface.View.Actor.Phone (drawPhone)


-- | その大きさの端末に実際に出る文字（切り取られた分は含まない）。折り返しをつなぐため、枠と空白は除く。
drawn :: (Int, Int) -> PhoneScreen -> Text
drawn size screen =
    T.filter (`notElem` ("│ " :: String)) . T.concat $
        [ TL.toStrict shown
        | row <- toList (displayOpsForPic (renderWidget Nothing [drawPhone Business screen] size) size)
        , TextSpan _ _ _ shown <- toList row
        ]


scanning :: Language -> PhoneScreen
scanning lang = presentPhone lang (advancePhone (ShowQr image) (beginPhone (AskSignIn "Alice")))
    where
        image = T.intercalate "\n" (replicate 27 (T.replicate 53 "#"))


-- | 文の全体が出ているか。
showsAll :: Text -> Text -> Bool
showsAll picture line = T.filter (/= ' ') line `T.isInfixOf` picture


spec :: Spec
spec = describe "UX-006 FR-ACT-002 11.7.4 drawPhone" do
    for_ [Japanese, English] \lang -> do
        it ("shows every sentence as a whole, in " <> show lang) do
            let
                screen = scanning lang
                picture = drawn (100, 60) screen
            for_ (phoneStage screen : phoneHint screen : phoneLines screen) \line ->
                picture `shouldSatisfy` (`showsAll` line)
        it ("keeps how to go on and how to leave visible when the QR does not fit, in " <> show lang) do
            let
                screen = scanning lang
                picture = drawn (60, 24) screen
            for_ [phoneStage screen, phoneHint screen] \line ->
                picture `shouldSatisfy` (`showsAll` line)
