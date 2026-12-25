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

import Control.Exception (IOException, throwIO, try)
import Control.Monad (foldM, guard, unless)
import Data.Bifunctor (first)
import Data.Either (fromRight, isLeft)
import Data.Foldable (traverse_)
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
import Infrastructure.Crypto.ObjectFailure (describeFailure)
import Infrastructure.Store.Identity (identityFile, loadIdentity, loadIdentityOrganization)
import Infrastructure.Store.KeyEnvelope (decodeKeyEnvelope)
import Infrastructure.Store.Layout
import Infrastructure.Store.Manifest
import Infrastructure.Store.Object (decodeKnownObject, verifiedAttestation, verifyObject)
import Infrastructure.Store.Pack (decodePack)
import Infrastructure.Store.StateCache
    ( StateCache (..)
    , readStateCache
    , stateCacheKey
    , writeStateCache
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


-- | 状態キャッシュを使わず全件を再生する（@owl check@、9.13.1）。
loadBookFull :: KeyStore -> FilePath -> UUID -> IO (Either StoreError StoredBook)
loadBookFull = loadBookWith False


loadBookWith :: Bool -> KeyStore -> FilePath -> UUID -> IO (Either StoreError StoredBook)
loadBookWith useCache store root peer = guarded (attempt readAttempts)
    where
        {- 読む前と後の様子が同じなら、その間に正本を書いた処理はない（書く処理は必ずどれかを変え、同じ様子は二度
        現れない）。そのとき、読んだ一覧・Manifest・記録は、どれも後の様子を取り始めた時点の正本である。
        違えば読み直す。書き続ける処理がいて何度読んでもそろわなければ、ロックを取って書く処理を止めてから読む -}
        attempt n = do
            -- 鍵は読込ごとに覚え直す（'KeyStore.rememberingKeyStore'。一度の読込の判断は、それぞれの鍵の最初に読んだ値で行う）
            keys <- KeyStore.rememberingKeyStore store
            before <- observe root peer
            -- 読む間に Pack にまとめられると、一覧にあったばらのファイルが読めなくなる。様子が変わっていれば読み直す
            result <- try @IOException (loadObserved useCache keys root peer before)
            after <- observe root peer
            if
                | sameObservation before after -> either throwIO pure result
                | n > 1 -> attempt (n - 1)
                | otherwise -> withLock root peer (lockedAttempt keys)
        lockedAttempt keys = do
            before <- observe root peer
            result <- loadObserved useCache keys root peer before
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


-- | @observed@ の様子の正本を読む。オブジェクトは一覧のもの、Manifest と受け入れた番号の記録は様子のバイト列から読む。
loadObserved
    :: Bool -> KeyStore -> FilePath -> UUID -> Observation -> IO (Either StoreError StoredBook)
loadObserved useCache keys root peer observed = do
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
            cacheKey <- localKey book
            -- 全件を再生するとき（owl check）も読む：キャッシュから続けた再生と比べるため（9.13.1）
            cached <- maybe (pure Nothing) (`readStateCache` root) cacheKey
            contents <- readAllResults (map snd files <> packs)
            let
                known = maybe Map.empty cacheObjects cached
                (looseContents, packContents) = splitAt (length files) contents
                loose = Set.fromList (mapMaybe fst files)
                -- 同じ ID のばらのファイルがあれば、そちらを採る
                located =
                    [(named, file, content) | ((named, file), content) <- zip files looseContents]
                        <> [ (Just objectId, file, Right bytes)
                           | (file, Right objects) <- unpacked
                           , (objectId, bytes) <- objects
                           , objectId `Set.notMember` loose
                           ]
                unpacked = [(file, decodePack bytes) | (file, Right bytes) <- zip packs packContents]
            traverse_ (either throwIO (const (pure ()))) packContents
            -- 復号と解析はオブジェクトごとに独立なので、同時に行う
            readObjects <-
                overAll (\(named, file, content) -> readKnown known book (named, file) content) located
            let
                decoded = map fst readObjects <> [Left (Unreadable file reason) | (file, Left reason) <- unpacked]
                verified = Map.fromList (mapMaybe snd readObjects)
                -- 覆うファイルが一つでも変わっていれば、キャッシュの状態を使わない。値の抹消（9.15.3）は TxDigest を
                -- 変えないので、末端の照合だけでは、消した値を含む状態を使い続けてしまう
                usable = do
                    cache <- cached
                    guard (cacheObjects cache `Map.isSubmapOf` verified)
                    pure cache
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
                        assembleFrom c = assemble c book table own numbered rollback left
                    (stored, prefixUsed) <- assembleFrom (if useCache then usable else Nothing)
                    let
                        -- 使えるキャッシュから続けた再生が、全件の再生と同じ状態になるか（失敗も違いに数える）
                        cacheDiffers =
                            not useCache && case assembleFrom usable of
                                Right (viaCache, True) -> storedState viaCache /= storedState stored
                                Right (_, False) -> False
                                Left _ -> True
                    case (identityOrg, membershipOrganization (bookMembership (storedState stored))) of
                        (Just org, Just actual)
                            | actual /= org ->
                                Left (Unreadable (identityFile root) "組織 ID が Membership と一致しない")
                        _ ->
                            pure
                                ( stored {
                                    storedReport =
                                        (storedReport stored) {reportSeenLost = undetectable, reportCacheDiffers = cacheDiffers}
                                    , storedKeyEnvelopes = [e | Right e <- objects]
                                    , storedSnapshot = snapshotOf observed (storedTips stored)
                                    }
                                , prefixUsed
                                )
            case (assembled, cacheKey) of
                (Right (stored, prefixUsed), Just key)
                    | not (Map.null (storedTxs stored)) -> do
                        let
                            entries = Map.restrictKeys verified (Set.fromList (map stxObject (Map.elems (storedTxs stored))))
                            fresh =
                                StateCache {
                                    cacheTips = tipDigests (storedTxs stored) (Map.keysSet (storedTxs stored))
                                    , cacheTxs = Map.keysSet (storedTxs stored)
                                    , cacheState = storedState stored
                                    , cacheObjects = entries
                                    }
                        -- 続きの再生の起点に使えて、すべてを覆い、証明も同じときだけ書き直さない。一つでも違えば、
                        -- この読込で検証・再生したものから作り直す（古いキャッシュを残さない）
                        unless
                            ( prefixUsed
                                && fmap cacheTxs cached == Just (cacheTxs fresh)
                                && fmap cacheTips cached == Just (cacheTips fresh)
                                && fmap cacheObjects cached == Just entries
                            )
                            (writeStateCache key root fresh)
                        pure (Right stored)
                _ -> pure (fst <$> assembled)
        {- 状態キャッシュにこの端末の検証の証明があるオブジェクトは、ファイルのバイト列が同じなら、署名の検証・正規形の
        照合を省き、復号して読むだけにする（設計書 12.4）。違えば（差し替え・壊れ・別のもの）検証する。
        Tx として読めたものは、次のキャッシュに置く検証の証明も返す。
        -}
        readKnown known book (named, file) result = case result of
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
        localKey (Id repo) =
            readKey keys repo peer SigningKey <&> \case
                Right (Just seed) -> Just (stateCacheKey seed (Id repo))
                _ -> Nothing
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
                Just _ -> first (unreadable file) do
                    v <- first describeFailure decoded
                    stored <- attestedTx book named v
                    unless (isCanonicalTx v (stxBody stored)) (Left "正規化されていない表現")
                    pure (stored, verifiedAttestation v)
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
