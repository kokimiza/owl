module Interface.Controller.Actor.SetupSpec (spec) where

import Data.IORef (atomicModifyIORef', modifyIORef', newIORef, readIORef)
import Data.Text (Text)
import Test.Hspec

import Interface.Catalog.Language (Language (English))
import Interface.Controller.Actor.Setup (Setup (..), askSetup)


spec :: Spec
spec = describe "6.25.8 最初の利用者の登録で尋ねること" do
    it "名前を空のままにすると、ほかを尋ねずに飛ばす" $
        answering ["  "] `shouldReturn` (Nothing, 1)
    it "FR-ACT-005 パスキーを登録しなければ、承認を必須にするかを尋ねず、必須にもしない" $
        answering ["Alice", ""] `shouldReturn` (Just ("Alice", False, False, False), 2)
    it "パスキーを登録するなら、そのままサインインし、承認の要否は答えに従う" do
        answering ["Alice", "y", "n"] `shouldReturn` (Just ("Alice", True, False, True), 3)
        answering ["Alice", "y", "y"] `shouldReturn` (Just ("Alice", True, True, True), 3)


-- | 答えを順に返し、結果と、尋ねた回数を返す。
answering :: [Text] -> IO (Maybe (Text, Bool, Bool, Bool), Int)
answering answers = do
    left <- newIORef answers
    asked <- newIORef 0
    result <- askSetup English \_ -> do
        modifyIORef' asked (+ 1)
        atomicModifyIORef' left \case
            a : rest -> (rest, a)
            [] -> ([], "")
    (,)
        ( (\wanted -> (setupName wanted, setupPasskey wanted, setupPolicy wanted, setupSignIn wanted))
            <$> result
        )
        <$> readIORef asked
