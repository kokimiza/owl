module Infrastructure.PresenceSpec (spec) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar, tryPutMVar)
import Control.Exception (ErrorCall (..), throwIO)
import Control.Monad (forever)
import System.Timeout (timeout)
import Test.Hspec

import Infrastructure.Passkey (PasskeyFailure (..))
import Infrastructure.Presence (cancellable)


spec :: Spec
spec = describe "FR-ACT-006 11.7.4 本人確認の中止" do
    it "利用者がやめたら、スマートフォンの応答を待たずに中止として返す" do
        stop <- newEmptyMVar
        _ <- tryPutMVar stop ()
        timeout 5_000_000 (cancellable (takeMVar stop) (forever (threadDelay 1_000_000)))
            `shouldReturn` Just (Left PasskeyCancelled :: Either PasskeyFailure ())
    it "確認が終われば、やめる合図を待たずにその結果を返す" do
        stop <- newEmptyMVar
        timeout 5_000_000 (cancellable (takeMVar stop) (pure (Right 'x'))) `shouldReturn` Just (Right 'x')
        -- 合図の待ちは残っていない：次に置いた合図を誰も取らない
        threadDelay 50_000
        putMVar stop ()
        threadDelay 50_000
        tryPutMVar stop () `shouldReturn` False
    it "通信の中の不具合を、中止や失敗に見せかけずに投げ直す" do
        stop <- newEmptyMVar
        cancellable (takeMVar stop) (throwIO (ErrorCall "bug") :: IO (Either PasskeyFailure ()))
            `shouldThrow` (== ErrorCall "bug")
