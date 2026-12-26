{-# LANGUAGE MultiWayIf #-}

-- | 帳簿の読込。書込と重なったら読み直す。
module Infrastructure.Store.Tx.Load
    ( loadBook
    , loadBookFull
    , loadBookWith
    , withConsistentBook
    , readAttempts
    , loadObserved
    )
where

import Control.Exception (IOException, evaluate, throwIO, try)
import Control.Monad (foldM, guard, join, unless, void)
import Data.Bifunctor (first)
import Data.Either (fromRight, isLeft, lefts, rights)
import Data.Functor ((<&>))
import Data.Maybe (fromMaybe, isJust, isNothing, mapMaybe)
import Data.UUID.Types (UUID)
import System.Directory (doesDirectoryExist)

import Data.Aeson qualified as Aeson
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Domain.Book
import Domain.Membership (membershipOrganization)
import Domain.Shared.Id (Id (..))
import Infrastructure.Codec (TxBody (..))
import Infrastructure.Crypto.KeyStore (KeySlot (..), KeyStore, readKey)
import Infrastructure.Store.AttestationCache
    ( attestationCacheKey
    , loadAttestations
    , saveAttestations
    )
import Infrastructure.Store.Identity (identityFile, loadIdentity, loadIdentityOrganization)
import Infrastructure.Store.KeyEnvelope (KeyEnvelope, decodeKeyEnvelope)
import Infrastructure.Store.Layout
import Infrastructure.Store.Manifest
import Infrastructure.Store.Object
    ( Attestation
    , decodeKnownObject
    , verifiedAttestation
    , verifyObject
    )
import Infrastructure.Store.Pack (decodePack)
import Infrastructure.Store.RecordCopy
    ( CopiedPack
    , PackSource
    , discardStaleCopies
    , loadRecordCopy
    , packSource
    , recordCopyKey
    , saveRecordCopy
    )
import Infrastructure.Store.Tx.Assemble
import Infrastructure.Store.Tx.Observation
import Infrastructure.Store.Tx.Stored

import Infrastructure.Crypto.KeyStore qualified as KeyStore


{- | 正本を読み込む。@peer@ は自端末（照合する Manifest の持ち主）。
読めないオブジェクト・Manifest、親の欠落・循環、再生の失敗は拒否する。目録との不一致は 'LoadReport' に入れて返す。
-}
loadBook :: KeyStore -> FilePath -> UUID -> IO (Either StoreError StoredBook)
loadBook = loadBookWith True


-- | 検証の証明を使わず、全件の署名と正規形を検証する（@owl check@、9.13.1）。
loadBookFull :: KeyStore -> FilePath -> UUID -> IO (Either StoreError StoredBook)
loadBookFull = loadBookWith False


loadBookWith :: Bool -> KeyStore -> FilePath -> UUID -> IO (Either StoreError StoredBook)
loadBookWith trusting store root peer = guarded (attempt readAttempts)
    where
        {- 読む前と後の様子が同じなら、その間に正本を書いた処理はない（書く処理は必ずどれかを変え、同じ様子は二度
        現れない）。そのとき、読んだ一覧・Manifest・記録は、どれも後の様子を取り始めた時点の正本である。
        違えば読み直す。書き続ける処理がいて何度読んでもそろわなければ、ロックを取って書く処理を止めてから読む -}
        attempt n = do
            -- 鍵は読込ごとに覚え直す（'KeyStore.rememberingKeyStore'。一度の読込の判断は、それぞれの鍵の最初に読んだ値で行う）
            keys <- KeyStore.rememberingKeyStore store
            before <- observe root peer
            -- 読む間に Pack にまとめられると、一覧にあったばらのファイルが読めなくなる。様子が変わっていれば読み直す
            result <- try @IOException (loadObserved trusting keys root peer before)
            after <- observe root peer
            if
                | sameObservation before after -> either throwIO pure result
                | n > 1 -> attempt (n - 1)
                | otherwise -> withLock root peer (lockedAttempt keys)
        lockedAttempt keys = do
            before <- observe root peer
            result <- loadObserved trusting keys root peer before
            after <- observe root peer
            pure if sameObservation before after then result else Left (StoreFailed ChangedWhileReading)


{- | 読み込んだ正本で @action@ を行い、その間に正本を書いた処理がなかったときだけ結果を採る（9.14 のバックアップの複製）。

読込と同じ考え方で、処理の後の様子が読込の様子と同じなら、処理が読んだファイル（どの端末の Manifest も含む。他の端末の
Manifest を受け入れると受け入れた番号の記録が変わる）は、その様子の時点のものである。違えば読み直してやり直し、
何度もそろわなければロックを取って書く処理を止めてから行う。@action@ はやり直してよいもの（作業用の場所に書くだけ）に限る。
-}
withConsistentBook
    :: KeyStore -> FilePath -> UUID -> (StoredBook -> IO a) -> IO (Either StoreError a)
withConsistentBook keys root peer action = guarded (attempt readAttempts)
    where
        attempt n =
            loadBook keys root peer >>= \case
                Left e -> pure (Left e)
                Right stored -> do
                    result <- try @IOException (action stored)
                    after <- observe root peer
                    if
                        | describes (storedSnapshot stored) after (storedTips stored) ->
                            either throwIO (pure . Right) result
                        | n > 1 -> attempt (n - 1)
                        -- ロックの中では書く処理がいないので、読込も処理も一時点のものになる
                        | otherwise -> withLock root peer (loadBook keys root peer >>= traverse action)


-- | 様子を取ったまま読み直す回数（それでもそろわなければロックを取って読む）。
readAttempts :: Int
readAttempts = 3


-- | 読んだオブジェクト（Tx か鍵配布の記録）と、次に検証を省くための証明。
type ReadObject = (Either StoreError (Either StoredTx KeyEnvelope), Maybe (UUID, Attestation))


-- | 読んだ Pack。
data PackRead = PackRead {
    packObjects :: ![ReadObject]
    , packCopy :: !(Maybe Copy)
    -- ^ この Pack の写し（9.13.5）。全体を読めなかった Pack にはない
    , packCopyDiffers :: !Bool
    -- ^ 検証し直した結果と違う写しがあった
    }


-- | 置いてある写しをそのまま使うか、新しく書くか。
data Copy = Reused | Renewed !PackSource !CopiedPack


-- | @observed@ の様子の正本を読む。オブジェクトは一覧のもの、Manifest と受け入れた番号の記録は様子のバイト列から読む。
loadObserved
    :: Bool -> KeyStore -> FilePath -> UUID -> Observation -> IO (Either StoreError StoredBook)
loadObserved trusting keys root peer observed = do
    identity <- loadIdentity root
    identityOrg <- loadIdentityOrganization root
    left <- leftovers root
    case identity of
        Left e -> pure (Left e)
        Right Nothing
            | Set.null (observedFiles observed) -> pure (Right (emptyStore left))
            | otherwise -> pure (Left (MissingIdentity root))
        Right (Just book) -> do
            case identityOrg of
                Left e -> pure (Left e)
                Right org -> loadWithOrg book org left
    where
        files = observedObjects observed
        packs = observedPacks observed
        loadWithOrg book identityOrg left = do
            signing <- localSeed book
            let
                cacheKey = (`attestationCacheKey` book) <$> signing
                copyKey = (`recordCopyKey` book) <$> signing
            discardStaleCopies root packs
            known <- maybe (pure Map.empty) (`loadAttestations` root) (guard trusting *> cacheKey)
            -- 読んだバイト列は、復号と解析が終わりしだい手放す（全件を同時に持たない。12.4）
            loose <- overAll (\(named, file) -> readAll file >>= readKnown known book named file) files
            packed <- overAll (readPack known book copyKey (Set.fromList (mapMaybe fst files))) packs
            let
                -- 写しのある Pack は、写しが検証の証明を兼ねる
                attested = loose <> concat [packObjects p | p <- rights packed, isNothing (packCopy p)]
                readObjects = loose <> concatMap packObjects (rights packed)
                -- 読めなかった Pack は最後に並べる
                decoded = map fst readObjects <> map Left (lefts packed)
                verified = Map.fromList (mapMaybe snd attested)
            manifest <- case observedManifest observed of
                Nothing -> pure (Right Nothing)
                Just bytes -> fmap Just <$> readManifestBytes keys root book peer peer bytes
            -- 書く処理は Manifest を先に置き換えるので、控えだけが進んで見えることはない（進んでいれば、読んだ後の様子が違う）。
            -- 覚えた古い控えで読み直すことはあるが、控えが古いだけなら食い違いとはしない（'rollbackSign'）
            checkpoint <- loadCheckpoint keys book peer
            let
                seen = case observedSeen observed of
                    SeenAbsent -> Just Map.empty
                    SeenBytes bytes -> decodeSeen bytes
                    SeenUnreadable -> Nothing
                assembled = do
                    objects <- sequenceA decoded
                    table <- foldM collect Map.empty [tx | Left tx <- objects]
                    own <- manifest
                    let
                        recorded = fromMaybe Map.empty seen
                        known' = fromRight Nothing checkpoint
                        -- 次の番号が、控えの番号を使い直さないようにする（同じ番号の違う Manifest は、他の端末が拒否する）
                        numbered = maybe recorded (\c -> Map.insertWith max peer (checkpointSeq c) recorded) known'
                        rollback = rollbackSign book (fst <$> own) (Map.lookup peer recorded) known'
                        undetectable =
                            isNothing seen
                                || isLeft checkpoint
                                || isJust own && isNothing known' && Map.notMember peer recorded
                    stored <- assemble book table own numbered rollback left
                    case (identityOrg, membershipOrganization (bookMembership (storedState stored))) of
                        (Just org, Just actual)
                            | actual /= org ->
                                Left (Unreadable (identityFile root) "組織 ID が Membership と一致しない")
                        _ ->
                            pure
                                stored {
                                    storedReport =
                                        (storedReport stored) {
                                            reportSeenLost = undetectable
                                            , reportCopiesDiffer = any packCopyDiffers (rights packed)
                                            }
                                    , storedKeyEnvelopes = [e | Right e <- objects]
                                    , storedSnapshot = snapshotOf observed (storedTips stored)
                                    }
            case (assembled, copyKey) of
                (Right _, Just key) ->
                    void
                        ( overAll
                            (uncurry (saveRecordCopy key root))
                            [(source, copy) | Right (PackRead {packCopy = Just (Renewed source copy)}) <- packed]
                        )
                _ -> pure ()
            case (assembled, cacheKey) of
                (Right stored, Just key)
                    | not (Map.null (storedTxs stored)) -> do
                        let
                            fresh = Map.restrictKeys verified (Set.fromList (map stxObject (Map.elems (storedTxs stored))))
                        -- 一つでも違えば、この読込で検証したものから作り直す（古い証明を残さない）
                        unless (fresh == known) (saveAttestations key root fresh)
                _ -> pure ()
            pure assembled
        readAll file = try @IOException (readStrict file)
        {- Pack 一つを読み、中のオブジェクトを読み終える。同じ ID のばらのファイルがあれば、そちらを採る。
        この Pack のバイト列の写し（9.13.5）があれば、復号・解析・変換を省いて写しの Tx を採る。証明を使わない読込では、
        写しを採らずにすべてを検証し、写しと比べる -}
        readPack known book copyKey loose file = do
            bytes <- readStrict file
            let
                source = packSource file bytes
                kept :: (UUID, a) -> Bool
                kept (objectId, _) = objectId `Set.notMember` loose
            copy <- maybe (pure Nothing) (\key -> loadRecordCopy key root source) copyKey
            case (decodePack bytes, guard trusting *> copy) of
                (Left e, _) -> pure (Left (Unreadable file e))
                (Right objects, Just rows) -> do
                    let
                        original = Map.fromDistinctAscList objects
                        restore (objectId, row) = case (row, Map.lookup objectId original) of
                            (Nothing, Just object) -> inPack known book file (objectId, object)
                            (Just tx, _) -> pure (Right (Left tx), Nothing)
                            (Nothing, Nothing) -> pure (Left (Unreadable file "写しにあるオブジェクトが Pack にない"), Nothing)
                    restored <- traverse restore (filter kept rows)
                    Right <$> evaluate (PackRead restored (Just Reused) False)
                (Right objects, Nothing) -> do
                    results <- traverse (inPack known book file) (filter kept objects)
                    let
                        -- すべてを読めた Pack だけを写す
                        fresh = guard (all kept objects) *> traverse copied (zip (map fst objects) results)
                        -- 計算を先送りにすると、書くまで Pack のバイト列をつかみ続ける（12.4）
                        copied = \case
                            (!objectId, (Right (Left tx), _)) -> tx `seq` Just (objectId, Just tx)
                            (!objectId, (Right (Right _), _)) -> Just (objectId, Nothing)
                            (_, (Left _, _)) -> Nothing
                        renewed
                            | isJust copy && copy == fresh = Just Reused
                            | otherwise = Renewed source <$> fresh
                    Right <$> evaluate (PackRead results renewed (isJust copy && isJust fresh && copy /= fresh))
        inPack known book file (objectId, bytes) = readKnown known book (Just objectId) file (Right bytes) >>= evaluate
        {- この端末の検証の証明があるオブジェクトは、ファイルのバイト列が同じなら、署名の検証・正規形の
        照合を省き、復号して読むだけにする（設計書 9.13.1）。違えば（差し替え・壊れ・別のもの）検証する。
        Tx として読めたものは、次のキャッシュに置く検証の証明も返す。
        -}
        readKnown known book named file result = case result of
            Left failure -> do
                -- オブジェクトの名前のフォルダは壊れたオブジェクト。ほかの失敗（権限など）はそのまま伝える
                folder <- doesDirectoryExist file
                if folder then pure (Left (Unreadable file "ファイルでない"), Nothing) else throwIO failure
            Right bytes -> do
                reused <- case named >>= (`Map.lookup` known) of
                    Nothing -> pure Nothing
                    Just attestation ->
                        decodeKnownObject keys peer book named attestation bytes <&> \case
                            Right v | Right tx <- attestedTx book named v -> Just (tx, attestation)
                            _ -> Nothing
                case reused of
                    Just (stored, attestation) -> pure (Right (Left stored), Just (stxObject stored, attestation))
                    Nothing ->
                        readObject book named file bytes <&> \case
                            Right (Left (stored, attestation)) ->
                                (Right (Left stored), Just (stxObject stored, attestation))
                            Right (Right envelope) -> (Right (Right envelope), Nothing)
                            Left e -> (Left e, Nothing)
        localSeed (Id repo) = join . either (const Nothing) Just <$> readKey keys repo peer SigningKey
        emptyStore left =
            StoredBook
                Nothing
                Map.empty
                Nothing
                emptyBookState
                Nothing
                Map.empty
                (LoadReport [] [] [] Nothing left False False)
                []
                (snapshotOf observed [])
        readObject book named file bytes =
            case Aeson.eitherDecodeStrict bytes of
                -- KeyEnvelope は DEK で暗号化しない（9.8.3）。署名の検証は使うときに行う
                Right value
                    | Right envelope <- decodeKeyEnvelope value ->
                        pure (Right (Right envelope))
                _ -> fmap (fmap Left) (readTx book named file bytes)
        readTx book named file bytes = do
            decoded <- verifyObject keys peer book named bytes
            pure case named of
                Nothing -> Left (Unreadable file "ファイル名がオブジェクトの ID でない")
                Just _ -> do
                    v <- first (unreadableObject file) decoded
                    first (Unreadable file) do
                        stored <- attestedTx book named v
                        unless (isCanonicalTx v (stxBody stored)) (Left "正規化されていない表現")
                        let
                            attestation = verifiedAttestation v
                        -- 計算を先送りにすると、証明がファイルのバイト列をつかみ続ける
                        attestation `seq` pure (stored, attestation)
        -- 同じ Tx ID：内容が同じなら重複として一つに、違えば Equivocation（9.3.4）
        collect table tx = case Map.lookup key table of
            Nothing -> Right (Map.insert key tx table)
            Just existing
                -- 値を消した写しと消していない写しが両方あるとき（抹消の途中で止まった）は、残っている値を消せるように、
                -- 消していない方を採る
                | stxDigest existing == stxDigest tx ->
                    Right
                        (if Set.size (stxErased tx) < Set.size (stxErased existing) then Map.insert key tx table else table)
                | otherwise -> Left (Equivocation key)
            where
                key = txId (bodyHeader (stxBody tx))
