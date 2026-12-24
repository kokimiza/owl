-- | 画面の遷移を待つ間の処理（設計書 11.7.3、UX-019・UX-020）：測る・内訳を添える・例外を区別する。
module Interface.TuiTransitSpec (spec) where

import Control.Exception (AsyncException (ThreadKilled), ErrorCall (..), fromException, throwIO)
import Test.Hspec

import Infrastructure.OpenBook (Elapsed (..), Stage (..), measure, newTimingSink)
import Interface.Catalog.Activity (Activity (..))
import Interface.Presenter.Activity (Completion (..))
import Interface.Tui (transitResult)
import Support.Fixtures (expectRight)


spec :: Spec
spec = describe "UX-019 UX-020 11.7.3 transitResult" $ do
    it "returns the work's value with a completion row: the activity, the count and the time taken" $ do
        sink <- newTimingSink
        result <- transitResult sink Searching (pure ((), Just 3))
        ((), done) <- expectRight "a finished transit" (either (Left . show) Right result)
        completedActivity done `shouldBe` Searching
        completedCount done `shouldBe` Just 3
        completedStages done `shouldBe` []
    it "attaches the stages measured during the work, and leaves the sink empty" $ do
        sink <- newTimingSink
        result <-
            transitResult sink SavingSettings do
                _ <- measure sink Saving (pure ())
                _ <- measure sink Reading (pure ())
                pure ((), Nothing)
        ((), done) <- expectRight "a finished transit" (either (Left . show) Right result)
        map fst (completedStages done) `shouldBe` [Reading, Saving]
        again <- transitResult sink SavingSettings (pure ((), Nothing))
        fmap (completedStages . snd) (either (Left . show) Right again) `shouldBe` Right []
    it "measures the whole work, not only its stages" $ do
        sink <- newTimingSink
        result <- transitResult sink Searching (length [1 .. 200000 :: Int] `seq` pure ((), Nothing))
        ((), done) <- expectRight "a finished transit" (either (Left . show) Right result)
        let
            Elapsed ns = completedTook done
        ns `shouldSatisfy` (> 0)
    it "turns a failure of the work into Left, so the screen can stop safely" $ do
        sink <- newTimingSink
        result <- transitResult sink SavingSettings (throwIO (ErrorCall "broken") :: IO ((), Maybe Int))
        either (fmap (\(ErrorCall m) -> m) . fromException) (const Nothing) result `shouldBe` Just "broken"
    it "does not swallow an asynchronous exception" $ do
        sink <- newTimingSink
        transitResult sink SavingSettings (throwIO ThreadKilled :: IO ((), Maybe Int))
            `shouldThrow` (== ThreadKilled)
