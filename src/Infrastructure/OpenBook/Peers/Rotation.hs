-- | 役割の変更・失効と、データ暗号化鍵の更新・配布（9.8.4）。
module Infrastructure.OpenBook.Peers.Rotation
    ( changePeerRole
    , revokeWithRotation
    , rotateWithDistribution
    , heldKeyVersion
    , renewKeys
    , replaceLostKeys
    , distributeEnvelopes
    )
where

import Control.Monad.Except (ExceptT (..), runExceptT, throwError, withExceptT)
import Control.Monad.IO.Class (liftIO)
import Data.Foldable (sequenceA_)
import Data.Maybe (isJust)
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
import Infrastructure.Crypto.Recovery (verifyRecoveryPackage)
import Infrastructure.Lineage.Recording (recoveryKeyFor)
import Infrastructure.Membership
import Infrastructure.OpenBook.Peers.Common
import Infrastructure.OpenBook.Session
import Infrastructure.OpenBook.Session.Lineage (deskFor, recordFolder, storeErrorOf)
import Infrastructure.Store.Initialize (recoveryFile)
import Infrastructure.Store.Layout (readStrict)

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
    if isJust (openedLineage session)
        then do
            verifyRecoveryCode session code
            (session', _) <-
                ExceptT
                    ( useCase session \env state ->
                        revokePeer env state (RevokePeerRequest target reason trusted version)
                    )
            pure (session', membershipEpoch (membershipOf session'))
        else do
            held <- heldKeyVersion session code
            (session', _) <-
                ExceptT
                    ( useCase session \env state ->
                        revokePeer env state (RevokePeerRequest target reason trusted version)
                    )
            renewKeys session' code held version
            ExceptT (distributeEnvelopes session')
            pure (session', membershipEpoch (membershipOf session'))


{- | 鍵を更新し、記録して、他の構成員へ新しい版を配る（9.8.4）。

記録する Tx（承認が要るなら承認を含む）を先に用意し、鍵を更新してから保存する。承認を得られなければ鍵を変えない。
鍵の更新の後で止まっても、次の実行は既に作った版をそのまま記録する。
-}
rotateWithDistribution
    :: OpenBook -> RecoveryCode -> IO (Either PeerError (OpenBook, Word32))
rotateWithDistribution session0 code = runExceptT do
    session <- ExceptT (ensureOrganization session0)
    let
        version = nextDataKeyVersion (membershipOf session)
    if isJust (openedLineage session)
        then do
            verifyRecoveryCode session code
            (saved, _) <-
                ExceptT
                    ( useCase session \env state ->
                        recordDataKeyRotation env state (RecordDataKeyRotationRequest version)
                    )
            pure (saved, version)
        else do
            held <- heldKeyVersion session code
            prepared <-
                withExceptT PeerFailure . ExceptT $
                    prepareUseCase session \env state ->
                        recordDataKeyRotation env state (RecordDataKeyRotationRequest version)
            renewKeys session code held version
            reopened <- withExceptT PeerStore (ExceptT (reopenBook session))
            (saved, _) <- withExceptT PeerFailure (ExceptT (saveCommitted reopened prepared))
            ExceptT (distributeEnvelopes saved)
            pure (saved, version)


{- | 記録のある帳簿で、復旧コードが今の復旧の鍵を開くか確かめる（何も変えない）。

鍵の更新そのものは記録に書くことで行い、新しい記録の鍵は受け取る相手への封筒として
付帯物に置かれる。コードは画面やログに出さない。
-}
verifyRecoveryCode :: OpenBook -> RecoveryCode -> ExceptT PeerError IO ()
verifyRecoveryCode session code = do
    book <- maybe (throwError PeerNoBook) pure (openedRepository session)
    let
        desk = deskFor (openedKeys session) (openedPeer session) book
        at = localStore (recordFolder (openedRoot session))
    opened <- liftIO (recoveryKeyFor desk at code)
    case opened of
        Left trouble -> throwError (PeerStore (storeErrorOf (openedRoot session) trouble))
        Right Nothing -> throwError PeerRecoveryCodeMismatch
        Right (Just _) -> pure ()


-- | 復旧コードとこの端末の鍵を確かめ、復旧パッケージの最新の版を返す（何も変えない）。
heldKeyVersion :: OpenBook -> RecoveryCode -> ExceptT PeerError IO Word32
heldKeyVersion session code = do
    Id repository <- maybe (throwError PeerNoBook) pure (openedRepository session)
    package <- liftIO (readStrict (recoveryFile (openedRoot session)))
    verified <-
        liftIO (verifyRecoveryPackage (openedKeys session) repository (openedPeer session) code package)
    maybe (throwError PeerRecoveryCodeMismatch) pure verified


-- | データ鍵を @version@ まで更新する。前に途中で止まって既にその版があれば、何もしない。
renewKeys :: OpenBook -> RecoveryCode -> Word32 -> Word32 -> ExceptT PeerError IO ()
renewKeys session code held version
    | held == version = pure ()
    | held > version = throwError PeerKeyUnavailable
    | otherwise = do
        renewed <-
            withExceptT PeerStore . ExceptT $
                rotateBookKeys (openedKeys session) (openedRoot session) (openedPeer session) code
        renewKeys session code renewed version


{- | 記録済みの版のうち、復旧パッケージにない鍵を作る。復旧の記録を書いた後にだけ使う。
更新の記録だけがあって鍵を配れる端末が残っていないと、その版を待ち続けて、記帳も分岐の解決もできない（CR4）。
ほかの端末はすべて失効しているので、同じ版の鍵を別に持つ構成員はいない。
-}
replaceLostKeys :: OpenBook -> RecoveryCode -> ExceptT PeerError IO ()
replaceLostKeys session code = do
    held <- heldKeyVersion session code
    renewKeys session code held (max held (membershipDataKeyVersion (membershipOf session)))


-- | 現在の構成員（自端末以外）へ、すべての版の鍵を包装して正本に置く。
distributeEnvelopes :: OpenBook -> IO (Either PeerError ())
distributeEnvelopes session = case (openedRepository session, membershipOrganization membership) of
    (Just (Id repository), Just org) -> do
        results <- traverse distribute (keyRecipients (Id (openedPeer session)) membership)
        pure (sequenceA_ results)
        where
            distribute member = do
                wrapped <-
                    wrapKeysForMember
                        (openedKeys session)
                        repository
                        (openedPeer session)
                        org
                        (membershipEpoch membership)
                        (memberPeer member)
                        (memberExchangeKey member)
                        (membershipDataKeyVersion membership)
                case wrapped of
                    Left _ -> pure (Left PeerKeyUnavailable)
                    Right envelopes -> Right () <$ writeKeyEnvelopes (openedRoot session) envelopes
    _ -> pure (Left PeerNoOrganization)
    where
        membership = membershipOf session
