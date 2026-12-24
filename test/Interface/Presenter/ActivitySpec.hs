-- | プレゼンター：画面の遷移を待つ間の処理中の表示（UX-019, NFR-LOC-001）。
module Interface.Presenter.ActivitySpec (spec) where

import Data.Containers.ListUtils (nubOrd)
import Data.Foldable (traverse_)
import Data.Time.Calendar (fromGregorian)
import Data.Time.Clock (NominalDiffTime, UTCTime (..), addUTCTime)
import Test.Hspec

import Data.Text qualified as T

import Infrastructure.OpenBook (Elapsed (..), Stage (..))
import Interface.Catalog.Activity (Activity (..))
import Interface.Catalog.Language (Language (..))
import Interface.Presenter.Activity


t0 :: UTCTime
t0 = UTCTime (fromGregorian 2027 1 4) 0


-- | @t0@ から待ち、@waited@ 秒後に表示した行。
waitedFor :: Language -> NominalDiffTime -> Activity -> ActivityRow
waitedFor lang waited activity = presentActivity lang (addUTCTime waited t0) 0 (activity, t0)


spec :: Spec
spec = describe "presentActivity" $ do
    it "names each activity differently, in each language" $
        traverse_
            ( \lang -> do
                let
                    lines' = map (activityLine . waitedFor lang 0) [minBound .. maxBound]
                nubOrd lines' `shouldBe` lines'
                lines' `shouldNotContain` [mempty]
            )
            [English, Japanese]
    it "speaks the chosen language" $ do
        activityLine (waitedFor English 0 SavingSettings) `shouldBe` "saving settings"
        activityLine (waitedFor Japanese 0 SavingSettings) `shouldBe` "設定を保存中"
    it "adds the whole seconds waited, from one second on" $ do
        activityLine (waitedFor Japanese 0.999 RecordingTransaction) `shouldBe` "取引を記録中"
        activityLine (waitedFor Japanese 1 RecordingTransaction) `shouldBe` "取引を記録中 · 1 秒"
        activityLine (waitedFor English 3.7 CreatingBook) `shouldBe` "creating the book · 3s"
    it "shows no negative wait when the screen's clock is behind the start" $
        activityLine (waitedFor English (-2) ReversingJournal) `shouldBe` "reversing the journal"
    it "turns a spinner with the frame" $ do
        let
            glyphs = [activityGlyph (presentActivity English t0 f (CreatingBook, t0)) | f <- [0 .. 3]]
        length (nubOrd glyphs) `shouldBe` 4
        glyphs `shouldNotContain` [mempty]
        all ((== 1) . T.length) glyphs `shouldBe` True
    describe "UX-020 11.7.3 presentCompletion" $ do
        let
            done activity count nanoseconds = Completion activity count (Elapsed nanoseconds) [] t0
            shownAt lang seconds completion = presentCompletion lang 6 (addUTCTime seconds t0) completion
        it "names the finished activity, its count and the seconds it took to two decimals" $ do
            fmap activityLine (shownAt Japanese 0 (done RecordingTransaction Nothing 123_456_789))
                `shouldBe` Just "取引の記録 · 0.12 秒"
            fmap activityLine (shownAt Japanese 0 (done Searching (Just 300) 40_000_000))
                `shouldBe` Just "探索検索 300 件 · 0.04 秒"
            fmap activityLine (shownAt English 0 (done Searching (Just 3) 2_005_000_000))
                `shouldBe` Just "search · 3 found · 2.01s"
        it "adds the measured stages in parentheses, and nothing when none was measured" $ do
            let
                staged =
                    (done RecordingTransaction Nothing 120_000_000) {
                        completedStages = [(Reading, Elapsed 30_000_000), (Saving, Elapsed 80_000_000)]
                        }
            fmap activityLine (shownAt Japanese 0 staged) `shouldBe` Just "取引の記録 · 0.12 秒（読込 0.03 · 保存 0.08）"
            fmap activityLine (shownAt English 0 staged)
                `shouldBe` Just "transaction recording · 0.12s (read 0.03s · save 0.08s)"
        it "rounds to the nearest hundredth, carrying into the whole seconds" $
            fmap activityLine (shownAt English 0 (done SavingSettings Nothing 999_999_999))
                `shouldBe` Just "settings save · 1.00s"
        it "fades like the network rows and is gone after the chosen seconds" $ do
            let
                fades = [activityFade =<< shownAt English s (done CreatingBook Nothing 0) | s <- [0, 2, 4, 5.5]]
            fades `shouldBe` map Just [minBound .. maxBound]
            shownAt English 6 (done CreatingBook Nothing 0) `shouldBe` Nothing
        it "names each finished activity differently and differently from the waiting row, in each language" $
            traverse_
                ( \lang -> do
                    let
                        finished = [activityLine row | a <- [minBound .. maxBound], Just row <- [shownAt lang 0 (done a Nothing 0)]]
                        waiting = map (activityLine . waitedFor lang 0) [minBound .. maxBound]
                    length finished `shouldBe` length waiting
                    nubOrd (finished <> waiting) `shouldBe` finished <> waiting
                )
                [English, Japanese]
        it "leaves the waiting row unfaded" $
            activityFade (waitedFor English 10 CreatingBook) `shouldBe` Nothing
