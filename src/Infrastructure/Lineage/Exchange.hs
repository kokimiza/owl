{- | 端末の間で、帳簿の記録をやり取りする（packages/eyrie/docs/design/08-owl.md 8.11、11-owl-interplay.md 11.1・11.10）。

運ぶのは hushway で、伝文の中身は見ない。ここでは、伝文を作り、受け取って確かめ、足りない鍵を取り込む。
-}
module Infrastructure.Lineage.Exchange
    ( greeting
    , answering
    , parcelLimit
    , receiving
    , settling
    , attestNow
    )
where

import Control.Monad (void)
import Control.Monad.Except (ExceptT (..), runExceptT, throwError, withExceptT)
import Control.Monad.IO.Class (liftIO)
import Data.ByteArray (convert)
import Data.ByteString (ByteString)
import Data.Foldable (find, toList)
import Data.Maybe (isJust, mapMaybe)
import Eyrie hiding (Judged, Refusal, Signed (..), Standpoint (..), Trouble)

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Domain.Authority.Recorded (Name (DeviceName), standingAs)
import Domain.Membership (PeerId)
import Infrastructure.Lineage.Envelope
import Infrastructure.Lineage.KeyRing
import Infrastructure.Lineage.Recording
import Infrastructure.Lineage.RecoveryKey
import Infrastructure.Lineage.Ruling (standingFrom)
import Infrastructure.Lineage.Spoken (Grant, permitted)


{- | 伝文の上限（11-owl-interplay.md 11.10）。hushway が運べる 16MiB から、包む分を引く。

計算はここ一か所だけにする。最大の記録が入らない値にはならない。
-}
parcelLimit :: ParcelLimit
parcelLimit = maybe smallestLimit id (mkParcelLimit (16 * 1024 * 1024 - 1024))


-- | 自分の持つものを知らせる挨拶。
greeting :: Desk -> OpenLineage -> IO (Either Trouble ByteString)
greeting desk (OpenLineage r _) = runExceptT do
    me <- registered r (deskPeer desk)
    toSend <$> withExceptT NotShared (ExceptT (greet r me))


{- | 相手の挨拶に、相手にないものを、伝文に分けて順に渡す。@peer@ は、接続で確かめた相手とする。失効した相手には、何も
渡さない。
-}
answering
    :: Desk
    -> OpenLineage
    -> PeerId
    -> ParcelLimit
    -> ByteString
    -> (ByteString -> IO ())
    -> IO (Either Trouble ())
answering desk (OpenLineage r _) peer limit hello send = runExceptT do
    me <- registered r (deskPeer desk)
    them <- registered r peer
    void (withExceptT NotShared (ExceptT (respond r me them limit hello send)))


{- | 届いた伝文を一つ受け取る。

届いた封筒は、置いただけでは使えない。鍵を取り込んでから、その鍵がなくて待たせていた記録を、もう一度取り込む。
-}
receiving :: Desk -> Store -> OpenLineage -> ByteString -> IO (Either Trouble OpenLineage)
receiving desk at (OpenLineage r _) bytes = runExceptT do
    record <- maybe (throwError NoDeviceKey) pure (deskRecord desk)
    me <- registered r (deskPeer desk)
    got <- withExceptT NotShared (ExceptT (receiveParcel r me (isOurs record) bytes))
    attached <- toList . attachedOnes <$> withExceptT NotAttached (ExceptT (attachedTo at))
    taken <- withExceptT KeysUnavailable (ExceptT (takeDelivered desk attached))
    let
        now = recordNow (imported (result got))
    if Set.null taken
        then pure (OpenLineage now (warnings got))
        else
            (\done -> OpenLineage (recordNow (result done)) (warnings got <> warnings done))
                <$> withExceptT (NotShared . NotTaken) (ExceptT (importCommits now []))
    where
        isOurs record one = isJust (addressed one) || not (Map.null (recoveryRecipients record [one]))


{- | やり取りが終わった後の始末（11-owl-interplay.md 11.10）。

渡すと決まっている鍵の封筒を作り、上限を超えた失効した著者の記録を捨て、増えた記録をまとめる。
捨てるのはやり取りの後だけにする。途中では、まだ要るものまで捨てかねない。
-}
settling :: Desk -> Store -> OpenLineage -> IO (Either Trouble OpenLineage)
settling desk at lineage@(OpenLineage r _) = runExceptT do
    deliver desk at lineage
    me <- registered r (deskPeer desk)
    shed' <- withExceptT NotShed (ExceptT (shed r me (64 * 1024 * 1024)))
    settled <- liftIO (tidied (openedBook shed'))
    -- 並行した失効と鍵の更新で、証言に使う鍵が残っていないことがある。そのときは証言だけを飛ばし、
    -- やり取り自体は終える。次の記録で新しい鍵が渡れば、証言も再開する
    liftIO (attestNow desk settled) >>= \case
        Right () -> pure settled
        Left (NotAttested NoKeyToShare) -> pure settled
        Left (NotAttested NotEnrolled) -> pure settled
        Left trouble -> throwError trouble


{- | ここまで進んだと証言し、控えをOSの資格情報の保管場所に置く（11-owl-interplay.md 11.10）。

記録・やり取り・捨てた後のどれでも呼ぶ。忘れると、帳簿のフォルダごと巻き戻されても気付けない。
-}
attestNow :: Desk -> OpenLineage -> IO (Either Trouble ())
attestNow desk (OpenLineage r _) = runExceptT do
    me <- registered r (deskPeer desk)
    signer <- signerAt' desk
    outside <- withExceptT KeysUnavailable (ExceptT (witnessCopy desk))
    bytes <- withExceptT NotAttested (ExceptT (attest r me signer (foldMap (pure . convert) outside)))
    withExceptT KeysUnavailable (ExceptT (keepWitnessCopy desk (convert bytes)))
    where
        signerAt' d =
            liftIO (deviceSigner d) >>= \case
                Right (Just signer) -> pure signer
                Right Nothing -> throwError NoDeviceKey
                Left e -> throwError (KeysUnavailable e)


-- | その端末の登録。いま記録を渡す相手であるものを選ぶ。
registered :: Record s Grant event state violation -> PeerId -> ExceptT Trouble IO Principal
registered r peer = maybe (throwError (NotShared NotServed)) pure (find (serves r) candidates)
    where
        candidates =
            foldMap
                (\now -> standingAs (standingFrom permitted now) (DeviceName peer))
                (mapMaybe (authorityOf (calculated r)) (Set.toList (adoptedHeads (calculated r))))
