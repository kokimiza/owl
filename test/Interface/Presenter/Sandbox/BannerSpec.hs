-- | 仮想帳簿であることの表示（設計書 6.24.8、MG17）。
module Interface.Presenter.Sandbox.BannerSpec (spec) where

import Data.Foldable (for_)
import Data.Time.Calendar (fromGregorian)
import Data.Time.Clock (UTCTime (..))
import Test.Hspec

import Data.Text qualified as T

import Interface.Catalog.Language (Language (..))
import Interface.Presenter.Sandbox.Banner
import Query.Diff (SemanticDiff (..))
import Query.SandboxView
import Support.Fixtures (mkId)


current, stale :: SandboxView
current =
    SandboxView {
        viewSandbox = mkId 1
        , viewName = "試算"
        , viewBase = mkId 2
        , viewCreatedAt = UTCTime (fromGregorian 2027 1 1) 0
        , viewTips = [mkId 2]
        , viewRecorded = 4
        , viewAsOf = Just (fromGregorian 2027 3 31)
        , viewDiff = SemanticDiff [] [] [] [] (Just (1000, -250))
        }
stale = current {viewTips = [mkId 3], viewDiff = SemanticDiff [] [mkId 3] [] [] Nothing}


spec :: Spec
spec = describe "Interface.Presenter.Sandbox.Banner" do
    it "MG17 どちらの言語でも、仮想帳簿・起点・記録の件数・損益の差を示し、古いときだけ古いと示す" $
        for_ [(English, "SANDBOX", "Stale"), (Japanese, "仮想帳簿", "古く")] \(lang, name, old) -> do
            let
                text = T.unlines (presentBanner lang [] current)
            for_ [name, "試算", "TX-", "4", "1,000", "-250", "2027-03-31"] \part ->
                text `shouldSatisfy` T.isInfixOf part
            text `shouldNotSatisfy` T.isInfixOf old
            T.unlines (presentBanner lang [] stale) `shouldSatisfy` T.isInfixOf old
    it "MG17 画面の札は、名前が長くても仮想帳簿・起点・古さが先に出る" $
        for_ [(English, "SANDBOX", "stale"), (Japanese, "仮想帳簿", "古い")] \(lang, name, old) -> do
            let
                front view = fst (T.breakOn "長い" (presentMark lang view {viewName = "長い名前"}))
            for_ [name, "TX-", "+4"] \part -> front current `shouldSatisfy` T.isInfixOf part
            front current `shouldNotSatisfy` T.isInfixOf old
            front stale `shouldSatisfy` T.isInfixOf old
