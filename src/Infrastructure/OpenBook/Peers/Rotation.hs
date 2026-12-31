-- | 役割の変更・失効と、データ暗号化鍵の更新・配布（9.8.4）。
module Infrastructure.OpenBook.Peers.Rotation
    ( changePeerRole
    , revokeWithRotation
    , rotateWithDistribution
    )
where

import Control.Monad.Except (ExceptT (..), runExceptT, throwError)
import Control.Monad.IO.Class (liftIO)
import Data.Word (Word32)
import Eyrie (localStore)

import Application.Command.Membership.RecordDataKeyRotation (recordDataKeyRotation)
import Application.Command.Membership.RevokePeer (revokePeer)
import Application.Port.Membership.ChangePeerRole (ChangePeerRoleRequest (..))
import Application.Port.Membership.RecordDataKeyRotation (RecordDataKeyRotationRequest (..))
import Application.Port.Membership.RevokePeer (RevokePeerRequest (..))
import Domain.Membership
import Domain.Shared.Epoch (Epoch (..))
import Domain.Shared.Id (Id (..), Kind (KTx))
import Domain.Shared.Reason (Reason)
import Infrastructure.Lineage.Recording (recoveryKeyFor)
import Infrastructure.OpenBook.Peers.Common
import Infrastructure.OpenBook.Session
import Infrastructure.OpenBook.Session.Lineage (deskFor, recordFolder, storeErrorOf)

import Application.Command.Membership.ChangePeerRole qualified as ChangeRoleCmd
import Application.Port.Membership.ChangePeerRole qualified as ChangePeerRolePort


changePeerRole :: OpenBook -> PeerId -> MemberRole -> IO (Either PeerError (OpenBook, Epoch))
changePeerRole session peer role = do
    ensured <- ensureOrganization session
    case ensured of
        Left e -> pure (Left e)
        Right session' ->
            fmap (fmap responseEpoch')
                <$> useCase
                    session'
                    (\env state -> ChangeRoleCmd.changePeerRole env state (ChangePeerRoleRequest peer role))
    where
        responseEpoch' = ChangePeerRolePort.responseEpoch


{- | 端末を失効させ、鍵を更新して残りの端末へ配る（9.8.4）。
復旧コードが正しいことを先に確かめる。失効後の記録は新しい版の鍵で暗号化される。
-}
revokeWithRotation
    :: OpenBook
    -> PeerId
    -> Reason
    -> Maybe (Id 'KTx)
    -> RecoveryCode
    -> IO (Either PeerError (OpenBook, Epoch))
revokeWithRotation session0 target reason trusted code = runExceptT do
    session <- ExceptT (ensureOrganization session0)
    let
        version = nextDataKeyVersion (membershipOf session)
    verifyRecoveryCode session code
    (session', _) <-
        ExceptT
            ( useCase session \env state ->
                revokePeer env state (RevokePeerRequest target reason trusted version)
            )
    pure (session', membershipEpoch (membershipOf session'))


{- | 鍵を更新し、記録して、他の構成員へ新しい版を配る（9.8.4）。

復旧コードを確認し、承認が要るときは承認を得てから鍵の更新を記録する。
-}
rotateWithDistribution
    :: OpenBook -> RecoveryCode -> IO (Either PeerError (OpenBook, Word32))
rotateWithDistribution session0 code = runExceptT do
    session <- ExceptT (ensureOrganization session0)
    let
        version = nextDataKeyVersion (membershipOf session)
    verifyRecoveryCode session code
    (saved, _) <-
        ExceptT
            ( useCase session \env state ->
                recordDataKeyRotation env state (RecordDataKeyRotationRequest version)
            )
    pure (saved, version)


{- | 復旧コードが今の復旧の鍵を開くか確かめる（何も変えない）。

鍵の更新そのものは記録に書くことで行い、新しい記録の鍵は受け取る相手への封筒として
付帯物に置かれる。コードは画面やログに出さない。
-}
verifyRecoveryCode :: OpenBook -> RecoveryCode -> ExceptT PeerError IO ()
verifyRecoveryCode session code = do
    case openedLineage session of
        Nothing -> throwError PeerNoBook
        Just _ -> pure ()
    book <- maybe (throwError PeerNoBook) pure (openedRepository session)
    let
        desk = deskFor (openedKeys session) (openedPeer session) book
        at = localStore (recordFolder (openedRoot session))
    opened <- liftIO (recoveryKeyFor desk at code)
    case opened of
        Left trouble -> throwError (PeerStore (storeErrorOf (openedRoot session) trouble))
        Right Nothing -> throwError PeerRecoveryCodeMismatch
        Right (Just _) -> pure ()
