{- | OS による違いをテストで扱う唯一の場所。OS の名前ではなく、製品がその機能を持つかで判断する。
機能がない環境では、理由を示して保留にする（黙って飛ばさない）。実装が入れば、そのまま実行される。
-}
module Support.Platform (requiringIpc) where

import Test.Hspec

import Data.UUID.Types qualified as UUID

import Infrastructure.IdGen (newIdSupply)
import Infrastructure.Ipc.Pipe (PipeError (PipeUnsupported), closePipes, openPipes)


-- | hushway との IPC が要るテスト。口がない OS だけを保留にし、それ以外の失敗はテスト自身に報告させる。
requiringIpc :: Spec -> Spec
requiringIpc = before_ do
    supply <- newIdSupply
    openPipes ("\\\\.\\pipe\\owl-probe-" <> UUID.toString (supply 0)) >>= \case
        Left PipeUnsupported -> pendingWith "この OS の IPC の口は未実装（T7-05）"
        Left _ -> pure ()
        Right pipes -> closePipes pipes
