{- | 記録がここまで進んだという証言と、記録の外に置く控え（packages/eyrie/docs/design/11-owl-interplay.md 11.10）。

証言は確定の条件ではない。保存した後に証言できなくても、保存した記録は残っている。失敗と返すと、利用者が同じ取引を
もう一度記録しかねないので、注意として返す。
-}
module Infrastructure.Lineage.Attesting
    ( attested
    , compared
    , registered
    , registrationOf
    , Registration (..)
    , principalNamed
    )
where

import Control.Monad.Except (ExceptT (..), runExceptT, throwError, withExceptT)
import Data.ByteArray (convert)
import Data.Foldable (find)
import Data.Functor ((<&>))
import Data.Maybe (mapMaybe)
import Eyrie hiding (Judged, Name, Refusal, Signed (..), Standpoint (..), Trouble)

import Data.Set qualified as Set

import Domain.Authority.Recorded (Name (DeviceName), enrolledAs, standingAs)
import Domain.Membership (PeerId)
import Infrastructure.Lineage.KeyRing
import Infrastructure.Lineage.Ruling (standingFrom)
import Infrastructure.Lineage.Spoken (Grant, permitted)
import Infrastructure.Lineage.Trouble


{- | ここまで進んだと証言し、控えを置く。記録・やり取り・捨てた後のどれでも呼ぶ。

証言できれば、前に付いた証言の注意は解ける。控えがなかったことの注意は残す。新しい控えは、その前の巻き戻しを示さない。
-}
attested :: Desk -> OpenLineage -> IO OpenLineage
attested desk lineage =
    attestNow desk lineage <&> \case
        Right () -> settledOf [BehindControl, AttestationSkipped, AttestationFailed] lineage
        Left trouble -> noticed [noticeOf trouble] lineage
    where
        noticeOf = \case
            NotAttested (Behind _) -> BehindControl
            NotAttested NoKeyToShare -> AttestationSkipped
            NotAttested NotEnrolled -> AttestationSkipped
            NotShared NotServed -> AttestationSkipped
            _ -> AttestationFailed


attestNow :: Desk -> OpenLineage -> IO (Either Trouble ())
attestNow desk (OpenLineage r _) = runExceptT do
    me <- registered r (deskPeer desk)
    signer <-
        withExceptT KeysUnavailable (ExceptT (deviceSigner desk)) >>= maybe (throwError NoDeviceKey) pure
    outside <- withExceptT KeysUnavailable (ExceptT (witnessCopy desk))
    bytes <- withExceptT NotAttested (ExceptT (attest r me signer (foldMap (pure . convert) outside)))
    withExceptT KeysUnavailable (ExceptT (keepWitnessCopy desk (convert bytes)))


{- | 開いたときに、控えと比べる。控えより古ければ巻き戻しの注意を、控えがないか読めなければ確かめられない注意を付ける。

控えを読めなくても、帳簿は開ける。一致したことにはしない。
-}
compared :: Desk -> OpenLineage -> IO OpenLineage
compared desk lineage@(OpenLineage r _) =
    runExceptT progress <&> \case
        Right BeforeControl -> noticed [BehindControl] lineage
        Right SameAsControl -> lineage
        Right PastControl -> lineage
        Right Unconfirmed -> noticed [ControlUnconfirmed] lineage
        Left _ -> noticed [ControlUnconfirmed] lineage
    where
        progress = do
            me <- registered r (deskPeer desk)
            outside <- withExceptT KeysUnavailable (ExceptT (witnessCopy desk))
            withExceptT (NotAttested . AttestUnread) (ExceptT (compareWith r me (convert <$> outside)))


-- | その端末の登録の状態。写しに登録がまだ届いていないことと、失効して渡さないことを分ける。
data Registration
    = -- | 登録が写しにない。相手に登録を含む記録を渡してもらう
      NotYetRegistered
    | -- | 登録はあるが、いま記録を渡す相手ではない
      NotServedNow
    | RegisteredNow Principal
    deriving stock (Eq, Show)


registrationOf :: Record s Grant event state violation -> PeerId -> Registration
registrationOf r peer = case find (serves r) candidates of
    Just principal -> RegisteredNow principal
    Nothing
        | null candidates -> NotYetRegistered
        | otherwise -> NotServedNow
    where
        candidates =
            foldMap
                (\now -> enrolledAs (standingFrom permitted now) (DeviceName peer))
                (mapMaybe (authorityOf (calculated r)) (Set.toList (adoptedHeads (calculated r))))


-- | その端末の登録。いま記録を渡す相手であるものを選ぶ。
registered :: Record s Grant event state violation -> PeerId -> ExceptT Trouble IO Principal
registered r peer = case registrationOf r peer of
    RegisteredNow principal -> pure principal
    _ -> throwError (NotShared NotServed)


-- | 名前で登録した主体。有効なものを先に選ぶ。解決の連名と許しの主体を引くために使う。
principalNamed :: Record s Grant event state violation -> Name -> Maybe Principal
principalNamed r name =
    case active <> enrolled of
        principal : _ -> Just principal
        [] -> Nothing
    where
        authorities = mapMaybe (authorityOf (calculated r)) (Set.toList (adoptedHeads (calculated r)))
        active = foldMap (\now -> standingAs (standingFrom permitted now) name) authorities
        enrolled = foldMap (\now -> enrolledAs (standingFrom permitted now) name) authorities
