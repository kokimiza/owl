{- | 端末の間で、帳簿の記録をやり取りする（packages/eyrie/docs/design/08-owl.md 8.11、11-owl-interplay.md 11.1・11.10）。

運ぶのは hushway で、伝文の中身は見ない。ここでは、伝文を作り、受け取って確かめ、足りない鍵を取り込む。
-}
module Infrastructure.Lineage.Exchange
    ( greeting
    , answering
    , parcelLimit
    , receiving
    , settling
    , settlingWithin
    , attestNow
    )
where

import Control.Monad (void)
import Control.Monad.Except (ExceptT (..), runExceptT, throwError, withExceptT)
import Control.Monad.IO.Class (liftIO)
import Data.ByteString (ByteString)
import Data.Foldable (toList)
import Data.Maybe (isJust)
import Eyrie hiding (Judged, Refusal, Signed (..), Standpoint (..), Trouble)

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Domain.Membership (PeerId)
import Infrastructure.Lineage.Envelope
import Infrastructure.Lineage.KeyRing
import Infrastructure.Lineage.Recording
import Infrastructure.Lineage.RecoveryKey


{- | 伝文の上限（11-owl-interplay.md 11.10）。

最大の記録一つと枠がちょうど入る大きさにする。これより小さいと最大の記録が渡せず、
これより大きいと hushway が運べる 16MiB に包む分が収まらない。
-}
parcelLimit :: ParcelLimit
parcelLimit = smallestLimit


-- | 自分の持つものを知らせる挨拶。
greeting :: Desk -> OpenLineage -> IO (Either Trouble ByteString)
greeting desk (OpenLineage r _) = runExceptT do
    me <- registered r (deskPeer desk)
    toSend <$> withExceptT NotShared (ExceptT (greet r me))


{- | 相手の挨拶に、相手にないものを、伝文に分けて順に渡す。@peer@ は、接続で確かめた相手とする。失効した相手には、何も
渡さない。伝文の大きさは、いつも 'parcelLimit' にする。
-}
answering
    :: Desk
    -> OpenLineage
    -> PeerId
    -> ByteString
    -> (ByteString -> IO ())
    -> IO (Either Trouble ())
answering desk (OpenLineage r _) peer hello send = runExceptT do
    me <- registered r (deskPeer desk)
    them <- registered r peer
    void (withExceptT NotShared (ExceptT (respond r me them parcelLimit hello send)))


{- | 届いた伝文を一つ受け取る。

届いた封筒は、置いただけでは使えない。鍵を取り込んでから、その鍵がなくて待たせていた記録を、もう一度取り込む。
-}
receiving :: Desk -> Store -> OpenLineage -> ByteString -> IO (Either Trouble OpenLineage)
receiving desk at lineage@(OpenLineage r _) bytes = runExceptT do
    record <- maybe (throwError NoDeviceKey) pure (deskRecord desk)
    me <- registered r (deskPeer desk)
    got <- withExceptT NotShared (ExceptT (receiveParcel r me (isOurs record) bytes))
    attached <- toList . attachedOnes <$> withExceptT NotAttached (ExceptT (attachedTo at))
    taken <- withExceptT KeysUnavailable (ExceptT (takeDelivered desk attached))
    let
        now = recordNow (imported (result got))
    if Set.null taken
        then pure (noticed (noticesOf lineage) (OpenLineage now (map StorageNotice (warnings got))))
        else
            ( \done ->
                noticed
                    (noticesOf lineage)
                    (OpenLineage (recordNow (result done)) (map StorageNotice (warnings got <> warnings done)))
            )
                <$> withExceptT (NotShared . NotTaken) (ExceptT (importCommits now []))
    where
        isOurs record one = isJust (addressed one) || not (Map.null (recoveryRecipients record [one]))


{- | やり取りが終わった後の始末（11-owl-interplay.md 11.10）。

渡すと決まっている鍵の封筒を作り、上限を超えた失効した著者の記録を捨て、増えた記録をまとめる。
捨てるのはやり取りの後だけにする。途中では、まだ要るものまで捨てかねない。
-}
settling :: Desk -> Store -> OpenLineage -> IO (Either Trouble OpenLineage)
settling = settlingWithin (64 * 1024 * 1024)


-- | 失効した著者の記録を置いてよい量（バイト）を決めて始末する。
settlingWithin :: Int -> Desk -> Store -> OpenLineage -> IO (Either Trouble OpenLineage)
settlingWithin allowance desk at lineage@(OpenLineage r _) = runExceptT do
    deliver desk at lineage
    me <- registered r (deskPeer desk)
    shed' <- withExceptT NotShed (ExceptT (shed r me allowance))
    settled <- liftIO (tidied (noticed (noticesOf lineage) (openedBook shed')))
    -- 並行した失効と鍵の更新で、証言に使う鍵が残っていないことがある。そのときは証言だけを飛ばし、
    -- やり取り自体は終える。次の記録で新しい鍵が渡れば、証言も再開する
    liftIO (attestNow desk settled) >>= \case
        Right () -> pure settled
        Left (NotAttested NoKeyToShare) -> pure (noticed [AttestationSkipped] settled)
        Left (NotAttested NotEnrolled) -> pure (noticed [AttestationSkipped] settled)
        Left _ -> pure (noticed [AttestationFailed] settled)
