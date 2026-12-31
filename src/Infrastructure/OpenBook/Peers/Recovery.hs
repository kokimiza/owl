-- | 復旧コードによる Owner の復旧（9.8.5）。
module Infrastructure.OpenBook.Peers.Recovery
    ( openForRecovery
    , PasskeyReset (..)
    , Recovered (..)
    , recoverOwnership
    , recoveryUses
    , RecoveryUse (..)
    )
where

import Control.Monad (unless)
import Control.Monad.Except (ExceptT (..), runExceptT, throwError, withExceptT)
import Control.Monad.IO.Class (liftIO)
import Data.ByteArray.Encoding (Base (Base16), convertToBase)
import Data.Foldable (toList)
import Data.Text (Text)
import Data.Time.Clock (UTCTime)
import Data.UUID.Types (UUID)
import Eyrie (Attachments (..), attachedTo, localStore)
import System.Directory (doesDirectoryExist)

import Data.ByteArray qualified as BA
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T
import Eyrie qualified as E
import Steady.Ed25519 qualified as Ed
import Steady.Utf8 qualified as Utf8

import Application.Command.Membership.RecoverOwner (recoverOwner)
import Application.Port.Membership.RecoverOwner (RecoverOwnerRequest (..))
import Domain.Actor (ActorClaim (..), ActorId, NewCredential)
import Domain.Book (bookMembership)
import Domain.Event (DomainEvent (MembershipEvent))
import Domain.Membership
import Domain.Shared.Actor (Actor (..))
import Domain.Shared.Epoch (Epoch (..))
import Domain.Shared.Id (Id (..))
import Infrastructure.Codec.Remark (Remark (saidAt), fromRemark)
import Infrastructure.Lineage.Application (bookApplication)
import Infrastructure.Lineage.KeyRing (custodyOf, recoveryChoice, takeAddressedTo)
import Infrastructure.Lineage.Recording
    ( chooseRecovery
    , openedBook
    , recoveryConflicts
    , recoveryKeyFor
    )
import Infrastructure.Lineage.RecoveryKey (recoveryExchange, recoverySecret, recoveryVerifier)
import Infrastructure.Lineage.Spoken (Spoken (Stated))
import Infrastructure.Lineage.Trouble (OpenLineage (..), Trouble (..))
import Infrastructure.Membership
import Infrastructure.OpenBook.Actor (runRecoveryUseCase)
import Infrastructure.OpenBook.Peers.Common
import Infrastructure.OpenBook.Session
import Infrastructure.OpenBook.Session.Lineage (deskFor, recordFolder, storeErrorOf)
import Infrastructure.Passkey.Failure (PasskeyFailure (..))
import Infrastructure.Store.Identity (loadIdentity, loadIdentityOrganization)


{- | 復旧コードで帳簿を開く（9.8.5）。正本は変えない。

この端末の鍵がなければ作り、復旧の鍵あての封筒から記録の鍵を
取り込んでから開く。違うコードでは何も取り込まない。コードも鍵も画面やログに出さない。
-}
openForRecovery
    :: KeyStore -> UUID -> Actor -> FilePath -> RecoveryCode -> IO (Either PeerError OpenBook)
openForRecovery keys peer actor root code = runExceptT do
    present <- liftIO (doesDirectoryExist (recordFolder root))
    unless present (throwError PeerNoBook)
    book <-
        withExceptT PeerStore (ExceptT (loadIdentity root))
            >>= maybe (throwError (PeerStore (MissingIdentity root))) pure
    let
        Id repository = book
        desk = deskFor keys peer book
        at = localStore (recordFolder root)
    _ <-
        liftIO (ensurePeerKeys keys repository peer)
            >>= either (const (throwError PeerKeyUnavailable)) pure
    recovery <-
        liftIO (recoveryKeyFor desk at code) >>= \case
            Left trouble -> throwError (PeerStore (storeErrorOf root trouble))
            Right Nothing -> throwError PeerRecoveryCodeMismatch
            Right (Just key) -> pure key
    attached <-
        liftIO (attachedTo at) >>= \case
            Left failure -> throwError (PeerStore (storeErrorOf root (NotAttached failure)))
            Right ones -> pure (toList (attachedOnes ones))
    _ <-
        liftIO (takeAddressedTo desk attached (recoveryExchange recovery))
            >>= either (const (throwError PeerKeyUnavailable)) pure
    withExceptT PeerStore (ExceptT (openBook keys peer actor root))


-- | 復旧に合わせて初期化する利用者のパスキー：利用者・新しいパスキー・その所有の証明を得る手順（AU7・AU12）。
data PasskeyReset = PasskeyReset ActorId NewCredential ProofCeremony


-- | 復旧・パスキーの初期化・鍵の更新は一つの記録。新しいコードを利用者に控え直させる。
data Recovered = Recovered {
    recoveredEpoch :: Epoch
    , recoveredNextCode :: RecoveryCode
    }
    deriving stock (Eq, Show)


{- | 新しい Owner として復旧する（9.8.5）。

既存の構成員はすべて失効し、鍵も更新する。パスキーの初期化は、復旧と同じ記録でだけ
行う（AU7）。復旧の鍵で署名し、その鍵は使い終えるので、新しい
復旧コードを返す。
-}
recoverOwnership
    :: OpenBook -> RecoveryCode -> Maybe PasskeyReset -> IO (Either PeerError Recovered)
recoverOwnership session code reset = runExceptT do
    case openedLineage session of
        Nothing -> throwError PeerNoBook
        Just _ -> pure ()
    book <- maybe (throwError PeerNoBook) pure (openedRepository session)
    org <- maybe (throwError PeerNoOrganization) pure (membershipOrganization (membershipOf session))
    let
        Id repository = book
        keys = openedKeys session
        peer = openedPeer session
        desk = deskFor keys peer book
        at = localStore (recordFolder (openedRoot session))
    (signing, exchange) <-
        liftIO (ensurePeerKeys keys repository peer)
            >>= either (const (throwError PeerKeyUnavailable)) pure
    recovery <-
        liftIO (recoveryKeyFor desk at code) >>= \case
            Left trouble -> throwError (PeerStore (storeErrorOf (openedRoot session) trouble))
            Right Nothing -> throwError PeerRecoveryCodeMismatch
            Right (Just key) -> pure key
    root <- maybe (throwError PeerKeyUnavailable) pure (recoveryVerifier recovery)
    let
        secret = recoverySecret recovery
        signatureAt state =
            BA.convert . Ed.sign secret (Ed.toPublic secret) $
                ownerRecoveryMessage org (membershipEpoch (bookMembership state)) (Id peer) signing exchange
        recover resetPasskey env state =
            recoverOwner
                env
                state
                (RecoverOwnerRequest (Id peer) signing exchange root (signatureAt state) resetPasskey)
        (actor', passkey, ceremony) = case reset of
            Nothing -> (openedActor session, Nothing, noProof)
            Just (PasskeyReset actor new prove) ->
                (User (Registered actor), Just (actor, new), prove)
    (saved, nextCode, _) <-
        withExceptT PeerFailure . ExceptT $
            runRecoveryUseCase
                session {openedActor = actor', openedPresence = Nothing}
                code
                ceremony
                (recover passkey)
    pure
        Recovered {
            recoveredEpoch = membershipEpoch (membershipOf saved)
            , recoveredNextCode = nextCode
            }
    where
        noProof _ _ = pure (Left PasskeyCredentialInvalid)


-- | 競合する使用の一覧は選択前の履歴から作る。既に選んだ端末でも両方を確かめられる。
data RecoveryUse = RecoveryUse {
    recoveryId :: Text
    , recoveryTime :: UTCTime
    , recoveryDevices :: [Text]
    , recoveryRevoked :: [Text]
    , recoverySelected :: Bool
    }
    deriving stock (Eq, Show)


recoveryUses :: KeyStore -> UUID -> FilePath -> Maybe Text -> IO (Either PeerError [RecoveryUse])
recoveryUses keys peer root selection = runExceptT do
    book <- withExceptT PeerStore (ExceptT (loadIdentity root)) >>= maybe (throwError PeerNoBook) pure
    org <-
        withExceptT PeerStore (ExceptT (loadIdentityOrganization root))
            >>= maybe (throwError PeerNoOrganization) pure
    let
        desk = deskFor keys peer book
        at = localStore (recordFolder root)
        name = Utf8.decodeUtf8 . convertToBase Base16 . E.commitIdBytes
        app = bookApplication book org Map.empty
    found <- withExceptT (PeerStore . storeErrorOf root . NotOpened) . ExceptT $
        E.withRecord E.Whole (E.bindRecord app (custodyOf desk) at) \done -> runExceptT do
            let
                held = openedBook done
            case held of
                OpenLineage r _ -> do
                    unless (null (E.troubles r)) (throwError PeerBookMismatch)
                    let
                        choices = [(p, i) | (p, ids) <- Map.toList (recoveryConflicts held), i <- Set.toList ids]
                    traverse
                        ( \(p, i) -> do
                            saved <- withExceptT (const PeerKeyUnavailable) (ExceptT (recoveryChoice desk p))
                            ref <- maybe (throwError PeerBookMismatch) pure (E.locate r i)
                            entry <-
                                withExceptT (const PeerBookMismatch) (ExceptT (E.readEntry r ref))
                                    >>= maybe (throwError PeerBookMismatch) pure
                            remark <- either (const (throwError PeerBookMismatch)) pure (fromRemark (E.about entry))
                            let
                                events = [e | Stated (MembershipEvent e) <- E.spoken entry]
                                device (Id raw) = T.pack (show raw)
                            pure
                                ( p
                                , i
                                , RecoveryUse
                                    (name i)
                                    (saidAt remark)
                                    [device d | OwnerRecovered d _ _ _ _ <- events]
                                    [device d | PeerRevoked d _ _ <- events]
                                    (saved == Just (E.commitIdBytes i))
                                )
                        )
                        choices
    choices <- ExceptT (pure found)
    case selection of
        Nothing -> pure [use | (_, _, use) <- choices]
        Just wanted -> case [(p, i) | (p, i, use) <- choices, recoveryId use == wanted] of
            [(p, i)] -> do
                _ <- withExceptT (PeerStore . storeErrorOf root) (ExceptT (chooseRecovery org desk at p i))
                pure [use {recoverySelected = id' == i} | (subject, id', use) <- choices, subject == p]
            _ -> throwError PeerBookMismatch
