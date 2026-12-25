-- | 競合の一覧と、利用者が選んだ解決の書込。
module Infrastructure.Sync.Store.Resolve
    ( syncConflicts
    , ResolveFailure (..)
    , resolveConflict
    )
where

import Control.Monad (when)
import Control.Monad.Except (ExceptT (..), liftEither, runExceptT, throwError, withExceptT)
import Control.Monad.IO.Class (liftIO)
import Data.Bifunctor (first)
import Data.Text (Text)
import Data.Time.Clock (getCurrentTime)
import Data.UUID.Types (UUID)

import Data.Map.Strict qualified as Map

import Domain.Actor (chooseApprover)
import Domain.Actor.Approval (ActorClaim (..))
import Domain.Book
import Domain.Book.Authorization (isApprovalRequired)
import Domain.Book.Merge
    ( ConflictReport
    , MergeError (..)
    , Merged (..)
    , ResolutionStamp (..)
    , conflictReport
    , resolveBranches
    )
import Domain.Event (DomainEvent (..))
import Domain.Membership (membershipDataKeyVersion, membershipEpoch)
import Domain.Shared.Actor (Actor (..))
import Domain.Shared.Id (Id (..), Kind (KTx))
import Infrastructure.Codec (TxBody (..), approvalDigest, encodeTxBody)
import Infrastructure.Codec.Redactable (plainBody)
import Infrastructure.Crypto.KeyStore (KeyStore)
import Infrastructure.IdGen (generateId)
import Infrastructure.Presence (ApprovalFailure (..), Presence (..), obtainApproval)
import Infrastructure.Store.Layout
    ( StoreError (..)
    , StoreReason (..)
    , guarded
    , withLock
    , writeDurably
    )
import Infrastructure.Store.Object (awaitsRenewedKey, encodeObject, objectPath)
import Infrastructure.Store.Tx (StoredBook (..), StoredTx (..), loadBook, storedHistory, storedTips)
import Infrastructure.Sync.Store.Merge


syncConflicts
    :: KeyStore
    -> FilePath
    -> UUID
    -> IO (Either StoreError (Maybe (ConflictReport, [(Id 'KTx, UUID)])))
syncConflicts keys root peer = do
    loaded <- loadBook keys root peer
    pure case loaded of
        Left e -> Left e
        Right stored -> Right case conflictReport (storedHistory stored) of
            Left _ -> Nothing
            Right report ->
                Just
                    ( report
                    , [ (txId (bodyHeader (stxBody tx)), bodyPeer (stxBody tx))
                      | tx <- Map.elems (storedTxs stored)
                      ]
                    )


-- | 競合の解決の失敗。正本は変わらない。
data ResolveFailure
    = ResolveNotSaved StoreError
    | ResolveRefused MergeError
    | -- | 承認を得られなかった（6.25.5）
      ResolveUnapproved ApprovalFailure
    deriving stock (Eq, Show)


{- | 競合のある分岐を、残す系列を選んで解決する（9.11.7）。

承認必須の方針（か、任意の承認の指定）では、解決 Tx の内容への承認を得てから書く。スマートフォンでの確認を待つ間は
ロックを持たず（同期の受信を止めない）、書く前に末端が変わっていないことを確かめる。
-}
resolveConflict
    :: KeyStore
    -> FilePath
    -> UUID
    -> Actor
    -> Maybe Presence
    -> Id 'KTx
    -> Text
    -> IO (Either ResolveFailure ())
resolveConflict keys root peer actor presence keep reason = runExceptT do
    stored <- saved (loadBook keys root peer)
    book <- maybe (throwError (ResolveRefused NothingToMerge)) pure (storedBookId stored)
    -- スマートフォンでの承認を求める前に断る
    let
        Id repository = book
    awaiting <-
        liftIO $
            awaitsRenewedKey
                keys
                repository
                peer
                (membershipDataKeyVersion (bookMembership (storedState stored)))
    when awaiting (throwError (ResolveNotSaved (StoreFailed RenewedKeyNotArrived)))
    now <- liftIO getCurrentTime
    nextTx <- liftIO generateId
    let
        state = storedState stored
        epoch = membershipEpoch (bookMembership state)
        stamp = ResolutionStamp {resolutionTx = nextTx, resolvedBy = actor, resolvedAt = now}
        contentOf header =
            liftEither . first (const (ResolveUnapproved DraftChanged)) $
                encodeTxBody (\t -> stxDigest <$> Map.lookup t (storedTxs stored)) peer epoch header []
    resolved <-
        liftEither (first ResolveRefused (resolveBranches stamp keep reason (storedHistory stored)))
    let
        header = mergedTx resolved
        required registry = isApprovalRequired registry epoch (txLink header) (mempty :: [DomainEvent])
    approved <- case (bookActors state, presence) of
        (Just registry, Just given) | required registry || presenceAlways given -> do
            approver <-
                maybe (throwError (ResolveUnapproved NoApprover)) pure $
                    chooseApprover registry epoch (presenceActor given)
            content <- contentOf header {txActor = User (Registered approver)}
            (claim, _) <-
                withExceptT ResolveUnapproved . ExceptT $
                    obtainApproval given registry epoch approver (approvalDigest content) []
            pure header {txActor = User claim}
        (Just registry, Nothing) | required registry -> throwError (ResolveRefused ResolveApprovalRequired)
        _ -> pure header
    body <- contentOf approved
    saved . guarded $ withLock root peer do
        current <- loadBook keys root peer
        case current of
            Left e -> pure (Left e)
            Right b
                | storedTips b /= storedTips stored -> pure (Left (Stale (storedTips stored) (storedTips b)))
                | otherwise -> do
                    Id objectId <- generateId
                    sealed <- encodeObject keys peer objectId book "Tx" (plainBody body) >>= either fail pure
                    writeDurably root False (objectPath root objectId) sealed
                    Right <$> updateManifestAfterMerge keys root peer book b approved body
    where
        saved :: IO (Either StoreError a) -> ExceptT ResolveFailure IO a
        saved = withExceptT ResolveNotSaved . ExceptT
