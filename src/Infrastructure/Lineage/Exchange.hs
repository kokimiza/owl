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
    , shedAllowance
    )
where

import Control.Monad (when)
import Control.Monad.Except (ExceptT (..), runExceptT, throwError, withExceptT)
import Data.ByteString (ByteString)
import Data.Foldable (toList)
import Data.Maybe (isJust)
import Eyrie hiding (Judged, Refusal, Signed (..), Standpoint (..), Trouble)

import Data.ByteString qualified as BS
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T

import Domain.Book.Step (judgedDirectory)
import Domain.Book.Step.Directory (Page (OrganizationPage), notedOn)
import Domain.Event (DomainEvent (MembershipEvent))
import Domain.Membership (MembershipEvent (OrganizationCreated), PeerId)
import Infrastructure.Lineage.Attesting
import Infrastructure.Lineage.Envelope
import Infrastructure.Lineage.KeyRing
import Infrastructure.Lineage.Recording
import Infrastructure.Lineage.RecoveryKey
import Infrastructure.Lineage.Trouble (settledOf)


{- | 伝文の上限（11-owl-interplay.md 11.10）。

最大の記録一つと枠がちょうど入る大きさにする。これより小さいと最大の記録が渡せず、
これより大きいと hushway が運べる 16MiB に包む分が収まらない。
-}
parcelLimit :: ParcelLimit
parcelLimit = smallestLimit


-- | 自分の持つものを知らせる挨拶。
greeting :: Desk -> OpenLineage -> IO (Either Trouble ByteString)
greeting desk (OpenLineage r _) = runExceptT do
    toSend
        <$> withExceptT
            NotShared
            ( ExceptT case registrationOf r (deskPeer desk) of
                RegisteredNow me -> greet r me
                NotYetRegistered -> greetUnregistered r
                NotServedNow -> pure (Left NotServed)
            )


{- | 相手の挨拶に、相手にないものを、伝文に分けて順に渡す。@peer@ は、接続で確かめた相手とする。失効した相手には、何も
渡さない。登録が写しにない相手と、渡してはならない相手は、区別して返す。伝文の大きさは、いつも 'parcelLimit' にする。
渡せなかったものの注意は、呼び手が蓄積できるよう返す。
-}
answering
    :: Desk
    -> OpenLineage
    -> PeerId
    -> ByteString
    -> (ByteString -> IO ())
    -> IO (Either Trouble [Notice])
answering desk (OpenLineage r _) peer hello send = runExceptT do
    -- 参加直後は自分の登録が届くまで応答を待つ。接続は登録の受信に必要。
    me <- case registrationOf r (deskPeer desk) of
        NotYetRegistered -> throwError (NotShared NotOneOfUs)
        _ -> registered r (deskPeer desk)
    them <- case registrationOf r peer of
        RegisteredNow principal -> pure principal
        NotYetRegistered -> throwError (NotShared NotOneOfUs)
        NotServedNow -> throwError (NotShared NotServed)
    map StorageNotice . warnings
        <$> withExceptT NotShared (ExceptT (respond r me them parcelLimit hello send))


{- | 届いた伝文を一つ受け取る。

届いた封筒は、置いただけでは使えない。鍵を取り込んでから、その鍵がなくて待たせていた記録を、もう一度取り込む。
-}
receiving :: Desk -> Store -> OpenLineage -> ByteString -> IO (Either Trouble OpenLineage)
receiving desk at lineage@(OpenLineage r _) bytes = runExceptT do
    -- 付帯物を置く前に、送る側と同じ上限を確かめる。
    when (BS.length bytes > limitBytes parcelLimit) $
        throwError (NotShared (NotUnderstandable (Broken BadLength)))
    record <- maybe (throwError NoDeviceKey) pure (deskRecord desk)
    got <-
        withExceptT
            NotShared
            ( ExceptT case registrationOf r (deskPeer desk) of
                RegisteredNow me -> receiveParcel r me (isOurs record) bytes
                NotYetRegistered -> receiveParcelUnregistered r (isOurs record) bytes
                NotServedNow -> pure (Left NotServed)
            )
    attached <- toList . attachedOnes <$> withExceptT NotAttached (ExceptT (attachedTo at))
    taken <- withExceptT KeysUnavailable (ExceptT (takeDelivered desk attached))
    let
        now = recordNow (imported (result got))
    let
        found = map findingNotice (findings (result got))
    updated <-
        if Set.null taken
            then
                pure
                    ( noticed
                        (noticesOf lineage)
                        (OpenLineage now (map StorageNotice (warnings got) <> found))
                    )
            else
                ( \done ->
                    noticed
                        (noticesOf lineage)
                        ( OpenLineage
                            (recordNow (result done))
                            (map StorageNotice (warnings got <> warnings done) <> found)
                        )
                )
                    <$> withExceptT (NotShared . NotTaken) (ExceptT (importCommits now []))
    if Map.null (recoveryConflicts updated)
        then pure updated
        else case updated of
            OpenLineage current _ -> case organizationOf (reading (calculated current)) of
                [org] -> ExceptT (reconsiderRecovery org desk at updated)
                _ -> throwError InConflict
    where
        organizationOf view =
            Set.toList . Set.fromList $
                [ org
                | state <- case view of
                    Agreed _ one -> [one]
                    Conflicted conflict -> Map.elems (branches conflict)
                , MembershipEvent (OrganizationCreated org _ _ _ _) <-
                    notedOn (const True) OrganizationPage (judgedDirectory state)
                ]
        isOurs record one =
            isJust (addressed one)
                || not (Map.null (recoveryRecipients record [one]))
                || T.isPrefixOf "owl/original-erasure/" (kind one)
        findingNotice = \case
            RolledBack _ -> BehindControl
            Contradicts _ _ -> WitnessContradiction
            Outdated _ _ -> ControlUnconfirmed


{- | やり取りが終わった後の始末（11-owl-interplay.md 11.10）。

渡すと決まっている鍵の封筒を作り、上限を超えた失効した著者の記録を捨て、増えた記録をまとめる。
捨てるのはやり取りの後だけにする。途中では、まだ要るものまで捨てかねない。
-}

{- | 始末の失敗は注意として返す。記録はもう保存されているので、失敗として返すと
同じ記録をもう一度書かせてしまう。鍵の封筒・捨てる作業・まとめる作業・証言の
どれが失敗しても、注意に残して次に開いたときに試す。
-}
settling :: Desk -> Store -> OpenLineage -> IO OpenLineage
settling = settlingWithin shedAllowance


{- | 失効した著者の、捨ててよい記録を置いてよい量（バイト、11-owl-interplay.md 11.10）。

仮の値である。ふつうの記録は 256 件まとめて約 0.3MB（eyrie設計書 4.5節の実測）なので、
64MiB はふつうの記録で約 5 万件分、最大の記録（16MiB 弱）で 4 件分に当たる。
失効した端末が容量を使い切るのをこの量で止めつつ、見直しに要る履歴は残す。
実物の帳簿と 10 万件の測定では確かめていない。測ったら見直す。
-}
shedAllowance :: Int
shedAllowance = 64 * 1024 * 1024


-- | 失効した著者の記録を置いてよい量（バイト）を決めて始末する。
settlingWithin :: Int -> Desk -> Store -> OpenLineage -> IO OpenLineage
settlingWithin allowance desk at lineage = do
    delivered <- delivering desk at lineage
    shed' <- case delivered of
        OpenLineage r _ ->
            runExceptT (registered r (deskPeer desk)) >>= \case
                Left _ -> pure (noticed [DiscardFailed] delivered)
                Right me ->
                    shed r me allowance >>= \case
                        Left _ -> pure (noticed [DiscardFailed] delivered)
                        Right done ->
                            pure
                                ( settledOf
                                    [DiscardFailed]
                                    (noticed (noticesOf delivered) (openedBook done))
                                )
    tidied shed' >>= attested desk
