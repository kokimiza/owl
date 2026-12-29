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
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (listToMaybe)
import Data.Set (Set)
import Data.Text (Text)
import Data.Time.Clock (getCurrentTime)
import Data.UUID.Types (UUID)
import Eyrie
    ( AppendFailure (KeysMissing, NoSafeKey, Unsound)
    , Choice (..)
    , CommitId
    , Document (Written)
    , Held (..)
    , KeyFailure (Declined)
    , Need (Key)
    , localStore
    , locate
    , position
    , refersTo
    , resolve
    , result
    , summary
    , waiting
    )
import System.Directory (doesDirectoryExist)

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Domain.Actor
    ( ActorCredential
    , ActorId
    , approvalCandidates
    , chooseApprover
    , credentialId
    )
import Domain.Actor.Approval (ActorClaim (..))
import Domain.Authority
    ( Permission (..)
    , Subject (Device)
    , permissionsOf
    )
import Domain.Authority.Recorded (Name (..))
import Domain.Authority.Speaker (speakerOf)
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
import Domain.Book.TxHistory (TxHistory, ancestorsOf, unionOfAncestors)
import Domain.Event (DomainEvent (..))
import Domain.Membership
    ( PeerId
    , currentMember
    , memberRole
    , membershipDataKeyVersion
    , membershipEpoch
    , membershipOrganization
    )
import Domain.Shared.Actor (Actor (..))
import Domain.Shared.Id (Id (..), Kind (KTx))
import Domain.Shared.Reason (Reason, mkReason, reasonToText)
import Infrastructure.Codec (TxBody (..), approvalDigest, encodeTxBody)
import Infrastructure.Codec.Redactable (plainBody)
import Infrastructure.Codec.Remark (Remark (..), toRemark)
import Infrastructure.Crypto.KeyStore (KeyStore)
import Infrastructure.IdGen (generateId)
import Infrastructure.Lineage.Application (txOf)
import Infrastructure.Lineage.Attesting (principalNamed, registered)
import Infrastructure.Lineage.Chronicle (Chronicle (..))
import Infrastructure.Lineage.Exchange (settling)
import Infrastructure.Lineage.KeyRing (Desk (..), deviceSigner)
import Infrastructure.Lineage.Recording (OpenLineage (..), lackedKeys, readBranches)
import Infrastructure.Lineage.Signing (passkeySigner)
import Infrastructure.Lineage.Spoken (whoIs)
import Infrastructure.Lineage.Trouble (noticesOf)
import Infrastructure.OpenBook.Session.Lineage
    ( deskFor
    , lineageIn
    , noticeChecks
    , recordFolder
    , storeErrorOf
    )
import Infrastructure.Presence
    ( ApprovalFailure (..)
    , ApprovalRequest (..)
    , Presence (..)
    , challengeDigestOf
    , obtainApproval
    )
import Infrastructure.Store.Identity (loadIdentity)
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
import Query.NetworkPulse (TrustCheck)


syncConflicts
    :: KeyStore
    -> FilePath
    -> UUID
    -> IO (Either StoreError (Maybe (ConflictReport, [(Id 'KTx, UUID)])))
syncConflicts keys root peer = do
    recorded <- doesDirectoryExist (recordFolder root)
    if recorded
        then recordedConflicts keys root peer
        else syncStoredConflicts keys root peer


syncStoredConflicts
    :: KeyStore
    -> FilePath
    -> UUID
    -> IO (Either StoreError (Maybe (ConflictReport, [(Id 'KTx, UUID)])))
syncStoredConflicts keys root peer = do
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
    -> IO (Either ResolveFailure [TrustCheck])
resolveConflict keys root peer actor presence keep reason = do
    recorded <- doesDirectoryExist (recordFolder root)
    if recorded
        then resolveRecorded keys root peer actor presence keep reason
        else resolveStored keys root peer actor presence keep reason


resolveStored
    :: KeyStore
    -> FilePath
    -> UUID
    -> Actor
    -> Maybe Presence
    -> Id 'KTx
    -> Text
    -> IO (Either ResolveFailure [TrustCheck])
resolveStored keys root peer actor presence keep reason = runExceptT do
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
                    Right . const [] <$> updateManifestAfterMerge keys root peer book b approved body
    where
        saved :: IO (Either StoreError a) -> ExceptT ResolveFailure IO a
        saved = withExceptT ResolveNotSaved . ExceptT


-- * 記録のある帳簿の競合と解決


-- | 記録のある帳簿の競合。系列ごとに読み、合わせた履歴から競合を求める。
recordedConflicts
    :: KeyStore
    -> FilePath
    -> UUID
    -> IO (Either StoreError (Maybe (ConflictReport, [(Id 'KTx, UUID)])))
recordedConflicts keys root peer = do
    opened <- lineageIn keys peer root False
    case opened of
        Left err -> pure (Left err)
        Right Nothing -> pure (Right Nothing)
        Right (Just (held, _, _)) -> do
            identity <- loadIdentity root
            case identity of
                Right (Just book) -> do
                    branches <- readBranches (deskFor keys peer book) held
                    pure case branches of
                        Left trouble -> Left (storeErrorOf root trouble)
                        Right read' ->
                            let
                                history = historyOf read'
                                written =
                                    [ (tx, unId by)
                                    | chronicle <- map snd read'
                                    , (tx, by) <- Map.toList (writtenBy chronicle)
                                    ]
                            in
                                Right case conflictReport history of
                                    Left _ -> Nothing
                                    Right report -> Just (report, written)
                _ -> pure (Left (MissingIdentity (recordFolder root)))
    where
        unId (Id u) = u


-- | 系列ごとの履歴を、Tx ごとに一つにまとめる。
historyOf :: [(CommitId, Chronicle)] -> TxHistory
historyOf branches =
    Map.elems
        ( Map.fromList
            [ (txId header, (header, events))
            | (_, chronicle) <- branches
            , (header, events) <- transcript chronicle
            ]
        )


{- | 記録のある帳簿で、残す系列を選んで解決する。

承認必須の方針では、承認する利用者のパスキーで連名する。承認が任意なら、管理する端末が
許し（'Domain.Authority.Unattended'）を使って解決する。どちらでも、解決した記録は
eyrie の解決として残り、外した系列は正本に残る。
-}
resolveRecorded
    :: KeyStore
    -> FilePath
    -> UUID
    -> Actor
    -> Maybe Presence
    -> Id 'KTx
    -> Text
    -> IO (Either ResolveFailure [TrustCheck])
resolveRecorded keys root peer actor presence keep given = runExceptT do
    reason <-
        liftEither (first (const (ResolveRefused EmptyResolveReason)) (mkReason given))
    opened <- saved (lineageIn keys peer root False)
    (held, chronicle, _) <-
        maybe (throwError (ResolveRefused NothingToMerge)) pure opened
    identity <- saved (loadIdentity root)
    book <-
        maybe
            (throwError (ResolveNotSaved (MissingIdentity (recordFolder root))))
            pure
            identity
    let
        desk = deskFor keys peer book
    branches <-
        withExceptT (ResolveNotSaved . storeErrorOf root) (ExceptT (readBranches desk held))
    let
        history = historyOf branches
        tips = map (txOf . fst) branches
    when (length tips < 2) (throwError (ResolveRefused NothingToMerge))
    when (keep `notElem` tips) (throwError (ResolveRefused (UnknownLocalTip keep)))
    let
        excluded =
            Set.toList
                ( unionOfAncestors history tips
                    `Set.difference` ancestorsOf history keep
                )
        state = chronicled chronicle
        epoch = membershipEpoch (bookMembership state)
        link =
            Resolves
                (keep :| filter (/= keep) tips)
                []
                excluded
                (reasonToText reason)
        required = case bookActors state of
            Just registry -> isApprovalRequired registry epoch link ([] :: [DomainEvent])
            Nothing -> False
    -- 承認を求める前に、競合の系列の外で鍵待ちの記録がないか確かめる（CR4）。
    -- 外す系列の中の鍵待ちは、解決を止めない
    case held of
        OpenLineage r _ -> do
            let
                inBranches =
                    Set.fromList
                        [ tx
                        | (_, branch) <- branches
                        , (header, _) <- transcript branch
                        , let
                            tx = txId header
                        ]
                waitingOutside =
                    [ held'
                    | held' <- Map.elems (waiting r)
                    , case need held' of
                        Key _ ->
                            maybe True ((`Set.notMember` inBranches) . txOf) (heldAs held')
                        _ -> False
                    ]
            when
                (not (null waitingOutside))
                (throwError (ResolveNotSaved (StoreFailed RenewedKeyNotArrived)))
    approving <- case (bookActors state, presence) of
        (Just registry, Just givenPresence)
            | required || presenceAlways givenPresence -> do
                approver <-
                    maybe (throwError (ResolveUnapproved NoApprover)) pure $
                        chooseApprover registry epoch (presenceActor givenPresence)
                credential <-
                    maybe (throwError (ResolveUnapproved NoApprover)) pure $
                        listToMaybe
                            [ c
                            | (holder, c) <- approvalCandidates registry epoch
                            , holder == approver
                            ]
                pure (Just (givenPresence, approver, credential))
        _
            | required -> throwError (ResolveRefused ResolveApprovalRequired)
            | otherwise -> pure Nothing
    outcome <-
        saved . guarded . withLock root peer $
            resolveLocked keys root peer desk tips excluded reason actor approving state
    liftEither outcome
    where
        saved :: IO (Either StoreError a) -> ExceptT ResolveFailure IO a
        saved = withExceptT ResolveNotSaved . ExceptT


resolveLocked
    :: KeyStore
    -> FilePath
    -> UUID
    -> Desk
    -> [Id 'KTx]
    -> [Id 'KTx]
    -> Reason
    -> Actor
    -> Maybe (Presence, ActorId, ActorCredential)
    -> BookState
    -> IO (Either StoreError (Either ResolveFailure [TrustCheck]))
resolveLocked keys root peer desk tips excluded reason actor approving state =
    fmap Right . runExceptT $ do
        -- ロックを取った後に最新を読み直し、承認の対象だった末端と変わっていないか確かめる
        fresh <-
            withExceptT ResolveNotSaved (ExceptT (lineageIn keys peer root False))
        (OpenLineage r _, _, _) <-
            maybe (throwError (ResolveRefused NothingToMerge)) pure fresh
        when
            (Set.fromList (map (txOf . refersTo) (Set.toList (position r))) /= Set.fromList tips)
            (throwError (ResolveRefused NothingToMerge))
        me <-
            withExceptT
                (const (ResolveNotSaved (StoreFailed RenewedKeyNotArrived)))
                (registered r (deskPeer desk))
        signer <-
            liftIO (deviceSigner desk) >>= \case
                Right (Just found) -> pure found
                _ -> throwError (ResolveNotSaved (StoreFailed KeyStoreUnavailableReason))
        let
            byTx = Map.fromList [(txOf commit, commit) | commit <- Set.toList (summary r)]
            drops =
                Set.fromList
                    [ ref
                    | tx <- excluded
                    , Just commit <- [Map.lookup tx byTx]
                    , Just ref <- [locate r commit]
                    ]
        when
            (Set.size drops /= length excluded)
            (throwError (ResolveNotSaved (StoreFailed (ExternalReason "外す記録を引けません"))))
        (agreeing, using) <- case approving of
            Just (presence, approver, credential) -> do
                person <-
                    maybe (throwError (ResolveUnapproved NoApprover)) pure $
                        principalNamed r (PersonName approver)
                passkey <-
                    maybe (throwError (ResolveUnapproved NoApprover)) pure $
                        principalNamed r (PasskeyName (credentialId credential))
                organization <-
                    maybe (throwError (ResolveUnapproved NoApprover)) pure $
                        membershipOrganization (bookMembership state)
                let
                    confirm challenge =
                        first (const Declined)
                            <$> presenceConfirm
                                presence
                                ( ApprovalRequest
                                    organization
                                    (challengeDigestOf challenge)
                                    approver
                                    [credential]
                                    []
                                )
                pure
                    ( Map.singleton passkey (passkeySigner confirm)
                    , Map.fromList
                        [ (whoIs me, devicePermissions state (deskPeer desk))
                        , (whoIs person, Set.fromList [PersonOf approver, Approve])
                        , (whoIs passkey, Set.singleton (PasskeyOf approver (credentialId credential)))
                        ]
                    )
            Nothing -> do
                waiver <-
                    maybe
                        ( throwError
                            (ResolveNotSaved (StoreFailed (ExternalReason "許しの登録がありません")))
                        )
                        pure
                        (principalNamed r WaiverName)
                pure
                    ( Map.empty
                    , Map.fromList
                        [ (whoIs me, devicePermissions state (deskPeer desk))
                        , (whoIs waiver, Set.singleton Unattended)
                        ]
                    )
        now <- liftIO getCurrentTime
        speaker <-
            maybe
                (throwError (ResolveNotSaved (StoreFailed (ExternalReason "人でない主体は解決できません"))))
                pure
                (speakerOf actor)
        remark <-
            liftEither
                ( first
                    (const (ResolveNotSaved (StoreFailed (ExternalReason "付随情報を書けません"))))
                    (toRemark (Remark speaker now using))
                )
        resolved <-
            liftIO
                ( resolve
                    r
                    me
                    signer
                    Choice {
                        drops = drops
                        , reason = Written (reasonToText reason)
                        , remark = remark
                        , agreeing = agreeing
                        }
                )
        case resolved of
            Left NoSafeKey ->
                throwError (ResolveNotSaved (StoreFailed RenewedKeyNotArrived))
            Left (KeysMissing _) ->
                throwError (ResolveNotSaved (StoreFailed RenewedKeyNotArrived))
            Left Unsound
                | not (Set.null (lackedKeys (OpenLineage r []))) ->
                    throwError (ResolveNotSaved (StoreFailed RenewedKeyNotArrived))
            Left _ ->
                throwError (ResolveNotSaved (StoreFailed (ExternalReason "競合を解決できませんでした")))
            Right done -> do
                settled <-
                    liftIO
                        ( settling
                            desk
                            (localStore (recordFolder root))
                            (OpenLineage (result done) [])
                        )
                pure (noticeChecks (noticesOf settled))


-- | この端末が使う権限。名簿の役割から決める。
devicePermissions :: BookState -> PeerId -> Set Permission
devicePermissions state peer =
    case currentMember peer (bookMembership state) of
        Just member -> permissionsOf (Device peer (memberRole member))
        Nothing -> Set.singleton (DeviceOf peer)
