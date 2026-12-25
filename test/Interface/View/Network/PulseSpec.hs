-- | View：右下の通信の表示と処理中の行（設計書 11.7.1・11.7.3、UX-019）。
module Interface.View.Network.PulseSpec (spec) where

import Brick.Main (renderWidget)
import Brick.Widgets.Core (txt, vBox)
import Data.Foldable (for_)
import Data.List (isInfixOf, isPrefixOf, tails)
import Graphics.Vty (Picture (..))
import Test.Hspec

import Data.Text qualified as T

import Interface.Presenter.Activity (ActivityRow (..))
import Interface.Presenter.Network.Pulse (Fade (..), Mood (..), PulsePanel (..), PulseRow (..))
import Interface.View.Network.Pulse (drawPulse)
import Support.Screen (layeredLines)


-- | 描いた結果の表示（行の並びを確かめるため、絵の中の文字列の位置を見る）。
drawn :: [ActivityRow] -> PulsePanel -> String
drawn activities panel = show (picLayers (renderWidget Nothing [drawPulse 1 activities panel] (60, 20)))


-- | @needle@ が最初に現れる位置。
position :: String -> String -> Maybe Int
position needle haystack = lookup True (zip (map (needle `isPrefixOf`) (tails haystack)) [0 ..])


spec :: Spec
spec = describe "UX-019 11.7.1 11.7.3 drawPulse" $ do
    let
        net = PulseRow "+" "net-row" Good Fresh
        status = PulseRow "o" "status-row" Calm Fresh
        busy = ActivityRow "*" "busy-row" Nothing
        done = ActivityRow "v" "done-row" (Just Settled)
    it "puts the activity rows between the network rows and the status, in order" $ do
        let
            picture = drawn [busy, done] (PulsePanel [net] status)
        map (`position` picture) ["net-row", "busy-row", "done-row", "status-row"]
            `shouldSatisfy` \ps -> all (/= Nothing) ps && and (zipWith (<) ps (drop 1 ps))
    it "shows only the network rows and the status when nothing is pending" $ do
        let
            picture = drawn [] (PulsePanel [net] status)
        "busy-row" `isInfixOf` picture `shouldBe` False
        map (`isInfixOf` picture) ["net-row", "status-row"] `shouldBe` [True, True]
    it "leaves every character of the screen above it as it is, wide ones included" $
        for_ [40 .. 43] \width -> do
            let
                sentence = T.replicate 40 "仕"
                rows =
                    layeredLines
                        (width, 10)
                        [drawPulse 1 [busy] (PulsePanel [net] status), vBox (replicate 5 (txt sentence))]
            take 5 rows `shouldBe` replicate 5 (T.replicate (width `div` 2) "仕")
            rows `shouldSatisfy` any ("+ net-row" `T.isSuffixOf`)
