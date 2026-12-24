{-# LANGUAGE MultiWayIf #-}

{- | Canonical Store の Tx の追記と読込（設計書 9.3〜9.6）。

書込（'appendTx'、9.5.1）：

1. @.owl/lock/@ を作成する。既にあれば 'Locked'
2. 正本を読み直し、判断に使った状態の末端と一致することを確かめる（不一致なら 'Stale'）。完全性の問題があれば 'Unhealthy'
3. Tx の body を作り（親は Tx ID と 'TxDigest' の組）、Envelope に包んで一時ファイルに書き、ディスクへ同期する
4. @store/objects/@ へ名前を変える ＝ 確定
5. 新しい Manifest（@seq + 1@、末端を更新）を一時ファイルに書き、ディスクへ同期し、名前を変える。
   @manifest-seen.toml@ の自端末の値を更新する
6. ロックを解除する（例外でも必ず）

読込（'loadBook'、9.6.1）：正本の様子（オブジェクトの一覧・自端末の Manifest と受け入れた番号の記録のバイト列）を取る →
@owl.toml@ → 一覧のオブジェクトの Envelope と body（正規化・版）→ 様子のバイト列の Manifest →
目録の照合（9.4.2）→ 親の 'TxDigest' の照合 → 線形化 → 再生 → もう一度様子を取り、読む前と同じときだけ結果を採る
（違えば読み直す。'StoreSnapshot'）。

状態キャッシュ（9.13.1、'Infrastructure.Store.StateCache'）：この端末が検証したオブジェクトは、ファイルのバイト列が
同じなら署名と正規形の検証を省いて復号だけする。TxDigest は毎回バイト列から計算し、キャッシュの状態は、覆う Tx が
線形化の接頭辞で、その末端の TxDigest が一致するときだけ続きの再生の起点にする。
-}
module Infrastructure.Store.Tx
    ( StoreError (..)
    , StoreReason (..)
    , IntegrityProblem (..)
    , LockOwner (..)
    , StoredBook (..)
    , StoredTx (..)
    , LoadReport (..)
    , appendTx
    , appendTxWithProofs
    , appendMigratedTx
    , appendKnown
    , StoreSnapshot
    , storedObjectFiles
    , packStored
    , storedManifestBytes
    , withConsistentBook
    , loadBook
    , loadBookFull
    , storedTips
    , storedHistory
    , attestedTx
    , isCanonicalTx
    , challengeValue
    , declaredValues
    , pendingErasures
    , eraseDeclared
    , eraseDeclaredLocked
    , unlock
    , loadLock
    )
where

import Control.Exception (IOException, throwIO, try)
import Control.Monad (filterM, foldM, guard, unless, when)
import Data.Aeson (Value)
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.Either (fromRight, isLeft)
import Data.Foldable (for_, toList, traverse_)
import Data.Functor ((<&>))
import Data.List (sort)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict (Map)
import Data.Maybe (fromMaybe, isJust, isNothing, mapMaybe)
import Data.Set (Set)
import Data.UUID.Types (UUID)
import Data.Word (Word64)
import System.Directory (doesDirectoryExist, doesFileExist, removePathForcibly)

import Data.Aeson qualified as Aeson
import Data.ByteString.Lazy qualified as LBS
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T

import Domain.Actor.Approval (ActorClaim (..))
import Domain.Actor.Registry (PasskeyEvidence)
import Domain.Book
import Domain.Book.State (recordTransaction)
import Domain.Event (DomainEvent (..))
import Domain.Membership
    ( MembershipEvent (..)
    , Permission (..)
    , hasPermissionAt
    , membershipDataKeyVersion
    , membershipEpoch
    , membershipOrganization
    , validAt
    , verifyOwnerRecovery
    )
import Domain.Redaction (RedactedValue (..), RedactionEvent (..))
import Domain.Shared.Actor (Actor (..))
import Domain.Shared.Digest (ManifestHash, TxDigest, sha256)
import Domain.Shared.Id (Id (..), Kind (KTx))
import Infrastructure.ActorValidation (validateActorTx)
import Infrastructure.Codec
    ( TxBody (..)
    , canonicalJson
    , decodeTxBody
    , encodeTxBodyWithProofs
    , recordMigration
    )
import Infrastructure.Codec.Redactable
    ( SaltSeed
    , SealedBody (..)
    , newSaltSeed
    , sealBody
    , sealedCount
    )
import Infrastructure.Crypto.KeyStore (KeySlot (..), KeyStore, readKey)
import Infrastructure.IdGen (newIdSupply)
import Infrastructure.Store.Identity
    ( identityFile
    , loadIdentity
    , loadIdentityOrganization
    , saveIdentityWithOrganization
    )
import Infrastructure.Store.KeyEnvelope (KeyEnvelope, decodeKeyEnvelope)
import Infrastructure.Store.Layout
import Infrastructure.Store.Manifest
import Infrastructure.Store.Object
    ( VerifiedObject
    , awaitsRenewedKey
    , decodeKnownObject
    , objectCandidates
    , objectPath
    , sealVerified
    , verifiedAttestation
    , verifiedBody
    , verifiedBodyBytes
    , verifiedErased
    , verifiedKind
    , verifiedSigned
    , verifiedSlots
    , verifyObject
    , withoutValues
    )
import Infrastructure.Store.Pack (decodePack, packCapacity, packFiles, packLoose, rewritePacks)
import Infrastructure.Store.StateCache
    ( StateCache (..)
    , readStateCache
    , stateCacheKey
    , writeStateCache
    )

import Infrastructure.Crypto.KeyStore qualified as KeyStore


-- | 読み込んだ Tx：body・'TxDigest'・保存オブジェクトの ID。
data StoredTx = StoredTx {
    stxBody :: TxBody
    , stxDigest :: TxDigest
    , stxObject :: UUID
    , stxSlots :: Int
    -- ^ 抹消できる値の数（消えているものを含む。9.15.3）
    , stxErased :: Set Int
    -- ^ 消えている値の番号
    , stxChallenge :: Maybe Value
    -- ^ 署名した body（承認・所有の証明がある Tx だけ。証拠のダイジェストの対象、6.25.2）
    }
    deriving stock (Eq, Show)


-- | 読み込んだ正本。
data StoredBook = StoredBook {
    -- @owl.toml@ の帳簿 ID（まだ作られていなければ 'Nothing'）
    storedBookId :: Maybe BookId
    , storedTxs :: Map (Id 'KTx) StoredTx
    -- ^ 正本に含める Tx（Manifest の末端から到達できるものと、その子孫で Manifest の更新の前に中断したもの）
    , storedLineage :: Maybe Lineage
    , storedState :: BookState
    , storedManifest :: Maybe (Manifest, ManifestHash)
    , storedSeen :: Map UUID Word64
    , storedReport :: LoadReport
    , storedKeyEnvelopes :: [KeyEnvelope]
    -- ^ 鍵配布の記録（9.8.3）。署名の検証は使うときに行う
    , storedSnapshot :: StoreSnapshot
    -- ^ 読み込む前の正本のファイルの様子。追記のときに変わっていなければ読み直さない（'appendKnown'）
    }
    deriving stock (Eq, Show)


{- | 正本の様子：オブジェクトの候補の一覧と、自端末の Manifest・受け入れた番号の記録（@manifest-seen.toml@）のバイト列。

正本を書く処理（追記・同期の受信と昇格・統合・解決）はすべてロックの中で書き、どれもこのどれかを変える。
オブジェクトは追記だけで消さず、Manifest の @seq@ と記録の番号は増えるだけなので、同じ様子が二度現れることはない。
Pack にまとめる・書き直す（'Infrastructure.Store.Pack'）と、新しい ID の Pack が増えるので、置き場所の変更も様子に現れる。
-}
data Observation = Observation {
    -- ばらのオブジェクトの候補
    observedObjects :: [(Maybe UUID, FilePath)]
    , observedPacks :: [FilePath]
    , observedManifest :: Maybe ByteString
    , observedSeen :: SeenFile
    }


data SeenFile = SeenAbsent | SeenBytes ByteString | SeenUnreadable
    deriving stock (Eq, Show)


{- | 名前の一覧と二つのファイルだけを読む（オブジェクトのファイルごとの属性は読まない。オブジェクトの数に比例する
問い合わせを追記のたびに払わないため。設計書 12.4）。
-}
observe :: FilePath -> UUID -> IO Observation
observe root peer = do
    objects <- objectCandidates root
    packs <- packFiles root
    let
        manifest = manifestPath root peer
    manifestExists <- doesFileExist manifest
    manifestBytes <- if manifestExists then Just <$> readStrict manifest else pure Nothing
    seenExists <- doesFileExist (seenFile root)
    seen <-
        if seenExists
            then either (const SeenUnreadable) SeenBytes <$> try @IOException (readStrict (seenFile root))
            else pure SeenAbsent
    pure (Observation objects packs manifestBytes seen)


{- | 正本を読み込んだときの様子（'Observation'）と、そのときの正本の末端。読込が作り、追記が書いたものから作り直す。

読込は、読む前と後の様子が同じときだけ結果を採るので、正本はその様子の時点の状態であり、オブジェクトは
この一覧のもの、Manifest と受け入れた番号の記録はこのバイト列から読んだものである（'loadBook'）。
追記（'appendKnown'）は、ロックの中の様子がこれと同じで、判断に使った末端がこの末端と同じときだけ、読み直さずに
読み込んだ正本で判断する。

既にあるオブジェクトの中身の差し替えはここでは見分けない（オブジェクトのファイルの中身は読まない）。新しい Tx は親を
検証済みの 'TxDigest' で参照するので、差し替えは次の読込・@owl check@ で親の不一致（'ParentDigestMismatch'）か、
読めないオブジェクトとして見つかる。直すには元のファイルを戻す（バックアップから復元するか、同期で取り直す。9.4.2）。
-}
data StoreSnapshot
    = StoreSnapshot (Set FilePath) (Maybe ByteString) SeenFile [Id 'KTx]
    | -- | 様子と結び付いていない正本（読込の途中の値）。どの様子とも一致しない
      Unobserved
    deriving stock (Eq, Show)


-- | 読み込んだ正本を構成したファイル（読込が読んだ、ばらのオブジェクトと Pack）。
storedObjectFiles :: StoredBook -> [FilePath]
storedObjectFiles b = case storedSnapshot b of
    StoreSnapshot files _ _ _ -> Set.toAscList files
    Unobserved -> []


-- | 様子のファイルの集合：ばらのオブジェクトの候補と Pack。
observedFiles :: Observation -> Set FilePath
observedFiles o = Set.fromList (map snd (observedObjects o) <> observedPacks o)


-- | 読み込んだ正本が使った自端末の Manifest のバイト列（読込の後にファイルを読み直さないため）。
storedManifestBytes :: StoredBook -> Maybe ByteString
storedManifestBytes b = case storedSnapshot b of
    StoreSnapshot _ manifest _ _ -> manifest
    Unobserved -> Nothing


snapshotOf :: Observation -> [Id 'KTx] -> StoreSnapshot
snapshotOf o = StoreSnapshot (observedFiles o) (observedManifest o) (observedSeen o)


-- | 様子が同じか（オブジェクトの一覧・Manifest・受け入れた番号の記録のバイト列）。
sameObservation :: Observation -> Observation -> Bool
sameObservation a b =
    observedFiles a == observedFiles b
        && observedManifest a == observedManifest b
        && observedSeen a == observedSeen b


-- | 読み込んだ正本が、この様子のもので、末端が @tips@ であるか。
describes :: StoreSnapshot -> Observation -> [Id 'KTx] -> Bool
describes snapshot o tips = case snapshot of
    StoreSnapshot files manifest seen recorded ->
        files == observedFiles o
            && manifest == observedManifest o
            && seen == observedSeen o
            && recorded == tips
    Unobserved -> False


-- | 目録の照合（9.4.2）と巻き戻しの検出（9.4.3）の結果、中断の残骸（9.5.3）。
data LoadReport = LoadReport {
    -- Error：照会はできるが更新を拒否する
    reportProblems :: [IntegrityProblem]
    , reportPending :: [Id 'KTx]
    -- ^ Info：Manifest の更新の前に中断した Tx。次の書込で Manifest に含める
    , reportUnreachable :: [Id 'KTx]
    -- ^ Warning：Manifest の末端から到達できず、その子孫でもない Tx。正本に含めない
    , reportRollback :: Maybe RollbackSign
    -- ^ Warning：自端末の Manifest が、この端末が最後に書いたものと食い違う
    , reportLeftovers :: [FilePath]
    -- ^ 中断した書込の一時ファイル。Tx としては存在しない
    , reportSeenLost :: Bool
    -- ^ Warning：受け入れた Manifest の番号の記録か、資格情報ストアの控えを読めない（またはどちらもない）ので、巻き戻しを検出できない
    , reportCacheDiffers :: Bool
    -- ^ Warning：全件を再生したとき（@owl check@）、状態キャッシュから続けた再生の結果が全件の再生と違った（9.13.1）
    }
    deriving stock (Eq, Show)


storedTips :: StoredBook -> [Id 'KTx]
storedTips = maybe [] (sort . toList . lineageTips) . storedLineage


-- | 正本の Tx（ヘッダとイベント）。統合の判断（'Application.Command.Merge'）に渡す。
storedHistory :: StoredBook -> [(TxHeader, [DomainEvent])]
storedHistory b = [(bodyHeader (stxBody t), bodyEvents (stxBody t)) | t <- Map.elems (storedTxs b)]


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
                Just _ -> first (Unreadable file) do
                    v <- decoded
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


-- | 復号した値を再び符号化して、元の表現と一致するか（9.2.3）。
isCanonicalTx :: VerifiedObject -> TxBody -> Bool
isCanonicalTx v tx =
    ( recordMigration (bodyMigratedFrom tx)
        <$> encodeTxBodyWithProofs
            (`Map.lookup` bodyParents tx)
            (bodyPeer tx)
            (bodyEpoch tx)
            (bodyHeader tx)
            (bodyEvents tx)
            (bodyCredentialProofs tx)
    )
        == Right (verifiedBody v)


{- | 復号したオブジェクトを Tx として読む。TxDigest は body の正規形のバイト列から計算する（キャッシュの値を使わない）。
正規化の照合（符号化し直して一致するか）は、検証の証明がないときだけ呼び出し側が行う。
-}
attestedTx :: BookId -> Maybe UUID -> VerifiedObject -> Either String StoredTx
attestedTx book named v = do
    objectId <- maybe (Left "ファイル名がオブジェクトの ID でない") Right named
    when (verifiedKind v /= "Tx") (Left ("Tx でない：" <> T.unpack (verifiedKind v)))
    tx <- decodeTxBody (verifiedBody v)
    when (txBook (bodyHeader tx) /= book) (Left "他の帳簿の Tx")
    pure
        ( StoredTx
            tx
            (sha256 (verifiedBodyBytes v))
            objectId
            (verifiedSlots v)
            (verifiedErased v)
            (challengeOf tx (verifiedSigned v))
        )


-- | 証拠のダイジェストの対象にする、署名した body。証拠のない Tx では持たない（読込の間、全件の body を残さない）。
challengeOf :: TxBody -> Value -> Maybe Value
challengeOf tx signed = case txActor (bodyHeader tx) of
    User (Approved _ _) -> Just signed
    _
        | null (bodyCredentialProofs tx) -> Nothing
        | otherwise -> Just signed


{- | 抹消を宣言した値（9.15.3）。読めた Tx のすべてから集める（競合の解決で除外した分岐の宣言も含める。
その端末では既に値を消しているため）。
-}
declaredValues :: Foldable f => f StoredTx -> Map (Id 'KTx) (Set Int)
declaredValues txs =
    Map.fromListWith
        (<>)
        [ (redactedTx value, Set.singleton (redactedSlot value))
        | stored <- toList txs
        , RedactionEvent (ValuesRedacted values _ _) <- bodyEvents (stxBody stored)
        , value <- toList values
        ]


-- | 抹消を宣言したのに、この端末のファイルにまだ残っている値。
pendingErasures :: StoredBook -> [(StoredTx, Set Int)]
pendingErasures b =
    [ (stored, rest)
    | (t, slots) <- Map.toList (declaredValues (storedTxs b))
    , Just stored <- [Map.lookup t (storedTxs b)]
    , let
        rest = Set.filter (\n -> n >= 0 && n < stxSlots stored) slots `Set.difference` stxErased stored
    , not (Set.null rest)
    ]


{- | 抹消を宣言した値を、この端末のファイルから消す（9.15.3）。消した Tx の数を返す。

同じオブジェクトがばらのファイルと Pack の両方にあれば、両方から消す。
ファイルごとに原子的に置き換え、途中で止まっても宣言は残っているので、次に開いたときに残りを消す。
値を写した派生データ（状態キャッシュ・検索用 Index）も消す。
-}
eraseDeclared :: KeyStore -> FilePath -> UUID -> IO (Either StoreError Int)
eraseDeclared keys root peer = guarded (withLock root peer (eraseDeclaredLocked keys root peer))


-- | 'eraseDeclared' のロックの中の処理。
eraseDeclaredLocked :: KeyStore -> FilePath -> UUID -> IO (Either StoreError Int)
eraseDeclaredLocked keys root peer =
    loadBook keys root peer >>= \case
        Left e -> pure (Left e)
        Right stored
            | Just book <- storedBookId stored
            , pending@(_ : _) <- pendingErasures stored -> do
                let
                    targets = Map.fromList [(stxObject tx, slots) | (tx, slots) <- pending]
                    erase objectId bytes =
                        withoutValues keys peer book (Map.findWithDefault Set.empty objectId targets) bytes
                            >>= either fail pure
                loose <- filterM (doesFileExist . objectPath root) (Map.keys targets)
                -- 先に Pack から消す。読込はばらのファイルを優先するので、逆の順で止まると、Pack に残った値を見つけられない。
                -- ばらのファイルがあるオブジェクトは Pack から除く（ばらの方を次に消す）
                rewritePacks root (Map.keys targets) \objectId bytes ->
                    if objectId `elem` loose then pure Nothing else Just . LBS.toStrict <$> erase objectId bytes
                for_ loose \objectId -> do
                    let
                        file = objectPath root objectId
                    readStrict file >>= erase objectId >>= writeDurably root True file
                exists <- doesDirectoryExist (cacheDir root)
                when exists (removePathForcibly (cacheDir root))
                pure (Right (length pending))
            | otherwise -> pure (Right 0)


-- | @txs@ のうち、ほかの @txs@ の親でないものの TxDigest（状態キャッシュが覆う Tx の内容に対応する値）。
tipDigests :: Map (Id 'KTx) StoredTx -> Set (Id 'KTx) -> Set TxDigest
tipDigests table txs =
    Set.fromList
        [ stxDigest stored
        | t <- Set.toList (txs `Set.difference` parents)
        , Just stored <- [Map.lookup t table]
        ]
    where
        parents =
            Set.fromList
                [ p
                | t <- Set.toList txs
                , Just stored <- [Map.lookup t table]
                , p <- Map.keys (bodyParents (stxBody stored))
                ]


{- | 目録の照合・親の 'TxDigest' の照合・線形化・再生（純粋）。状態キャッシュを再生の起点に使ったかも返す
（覆う Tx が線形化の接頭辞で、その末端の TxDigest がキャッシュの値と一致するときだけ使う）。
-}
assemble
    :: Maybe StateCache
    -> BookId
    -> Map (Id 'KTx) StoredTx
    -> Maybe (Manifest, ManifestHash)
    -> Map UUID Word64
    -> Maybe RollbackSign
    -> [FilePath]
    -> Either StoreError (StoredBook, Bool)
assemble cached book table own seen rollback left = do
    let
        tips = maybe Map.empty (manifestTips . fst) own
        tipProblems =
            [ problem
            | (t, d) <- Map.toList tips
            , problem <- case Map.lookup t table of
                Nothing -> [TipMissing t]
                Just stored -> [TipDigestMismatch t | stxDigest stored /= d]
            ]
        covered = ancestors table (Map.keysSet tips)
        countProblems =
            [ CountMismatch expected (Set.size covered)
            | Just (m, _) <- [own]
            , let
                expected = manifestTxCount m
            , expected /= Set.size covered
            ]
        -- 末端が欠けていれば、その親は分からない。照会のため、最初の Tx からつながるものをすべて読む（更新は拒否する）
        tipMissing = any (`Map.notMember` table) (Map.keys tips)
        pending =
            descendants
                table
                (Map.keysSet tips `Set.intersection` Map.keysSet table)
                covered
                (null own || tipMissing)
        canonical = Map.restrictKeys table (covered <> pending)
        unreachable = Map.keys (Map.withoutKeys table (covered <> pending))
        parentProblems =
            [ ParentDigestMismatch (key t) p
            | t <- Map.elems canonical
            , (p, d) <- Map.toList (bodyParents (stxBody t))
            , Just parent <- [Map.lookup p table]
            , stxDigest parent /= d
            ]
        -- 抹消を宣言した値の欠落は正常、宣言していない欠落は Error（CHK-INT-04）
        valueProblems =
            [ ValueMissing (key t) n
            | t <- Map.elems canonical
            , not (Set.null (stxErased t))
            , n <- Set.toList (stxErased t `Set.difference` Map.findWithDefault Set.empty (key t) declared)
            ]
        declared = declaredValues table
        key = txId . bodyHeader . stxBody
        report =
            LoadReport
                (tipProblems <> countProblems <> parentProblems <> valueProblems)
                (Set.toAscList pending)
                unreachable
                rollback
                left
                False
                False
    if Map.null canonical
        then
            pure
                ( StoredBook
                    (Just book)
                    canonical
                    Nothing
                    emptyBookState
                    own
                    seen
                    report
                    []
                    Unobserved
                , False
                )
        else do
            let
                headers = map (bodyHeader . stxBody) (Map.elems canonical)
            lineage <- first StoreLineage (linearize headers)
            let
                excluded =
                    Set.fromList
                        [ i
                        | h <- lineageOrder lineage
                        , Resolves _ _ xs _ <- [txLink h]
                        , i <- xs
                        ]
                replay state h
                    | txId h `Set.member` excluded = Right (recordExcludedTransaction h state)
                    | otherwise = case Map.lookup (txId h) canonical of
                        Nothing -> replayTransaction h [] state
                        Just stored -> do
                            ancestor <- ancestorState state h
                            validateMembershipTx ancestor (stxBody stored)
                            validateActorForLoad ancestor stored
                            replayTransaction h (bodyEvents (stxBody stored)) state
                -- 分岐していないときは再生中の状態がそのまま祖先。
                -- 分岐しているときは、親からたどれる Tx だけを再生し直す
                -- （別の系列の利用者の変更で判定しないため）。
                ancestorState state h
                    | not (isDiverged lineage) = Right state
                    | otherwise =
                        replayHistory
                            [ (ancestorHeader, eventsOf ancestorHeader)
                            | ancestorHeader <- lineageOrder lineage
                            , txId ancestorHeader `Set.member` ancestorsOf h
                            ]
                ancestorsOf h = go Set.empty (txParents (txLink h))
                    where
                        go visited [] = visited
                        go visited (t : rest)
                            | t `Set.member` visited = go visited rest
                            | otherwise = case Map.lookup t canonical of
                                Nothing -> go (Set.insert t visited) rest
                                Just stored ->
                                    go
                                        (Set.insert t visited)
                                        (txParents (txLink (bodyHeader (stxBody stored))) <> rest)
                eventsOf h = maybe [] (bodyEvents . stxBody) (Map.lookup (txId h) canonical)
            let
                order = lineageOrder lineage
                prefix = case cached of
                    Just cache
                        | Set.null (cacheTxs cache `Set.intersection` excluded)
                        , let
                            taken = takeWhile (\h -> txId h `Set.member` cacheTxs cache) order
                        , Set.fromList (map txId taken) == cacheTxs cache
                        , tipDigests canonical (cacheTxs cache) == cacheTips cache ->
                            Just (cacheState cache, drop (length taken) order)
                    _ -> Nothing
            state <- first StoreReplay (uncurry (foldM replay) (fromMaybe (emptyBookState, order) prefix))
            pure
                ( StoredBook
                    (Just book)
                    canonical
                    (Just lineage)
                    state
                    own
                    seen
                    report
                    []
                    Unobserved
                , isJust prefix
                )


{- | 本人確認を祖先の登録簿で確かめる（6.25.4）。

正本に既にある Tx でも、承認の改変・移し替え・停止後の承認は読込で拒否する。
-}
validateActorForLoad :: BookState -> StoredTx -> Either TransactionError ()
validateActorForLoad state stored =
    either
        (const (Left ActorTxRejected))
        Right
        (validateActorTx state (challengeValue stored) (stxBody stored))


-- | 証拠のダイジェストの対象。証拠のない Tx では使わない値で、証拠と一致することはない。
challengeValue :: StoredTx -> Value
challengeValue = fromMaybe Aeson.Null . stxChallenge


{- | Membership のイベントの作者を確かめる（6.22.3、FR-MEM-005）。
変更は、その Tx の Epoch で ManageMembership を持っていた端末の署名でなければならない。
署名そのものは Envelope の検証で確かめている。組織の作成は最初の Tx にだけ現れる。
-}
validateMembershipTx :: BookState -> TxBody -> Either TransactionError ()
validateMembershipTx state body = traverse_ checkEvent (bodyEvents body)
    where
        membership = bookMembership state
        author = Id (bodyPeer body)
        epoch = bodyEpoch body
        checkEvent = \case
            MembershipEvent event -> case event of
                OrganizationCreated {}
                    | membershipOrganization membership == Nothing -> Right ()
                    | otherwise -> Left (MembershipTxRejected)
                OwnerRecovered peer signing exchange signature
                    | verifyOwnerRecovery membership peer signing exchange signature -> Right ()
                    | otherwise -> Left (MembershipTxRejected)
                DataKeyRotated _
                    | epoch <= membershipEpoch membership
                    , Just _ <- validAt author epoch membership ->
                        Right ()
                    | otherwise -> Left (MembershipTxRejected)
                _
                    | epoch <= membershipEpoch membership
                    , hasPermissionAt author ManageMembership epoch membership ->
                        Right ()
                    | otherwise ->
                        Left (MembershipTxRejected)
            _ -> Right ()


-- | 末端から親をたどって到達できる Tx（表にない親はたどらない）。
ancestors :: Map (Id 'KTx) StoredTx -> Set (Id 'KTx) -> Set (Id 'KTx)
ancestors table = go Set.empty . toList
    where
        go seen = \case
            [] -> seen
            t : rest
                | t `Set.member` seen -> go seen rest
                | Just stored <- Map.lookup t table ->
                    go (Set.insert t seen) (Map.keys (bodyParents (stxBody stored)) <> rest)
                | otherwise -> go seen rest


{- | Manifest の末端の子孫で、まだ Manifest に含まれていない Tx（9.4.2 の Info）。
親がすべて末端か、既に子孫と分かった Tx であるものを、末端から子の向きにたどる。
Manifest がなければ（最初の書込の前に中断した、別の端末から複製した帳簿）、最初の Tx から始める。
-}
descendants :: Map (Id 'KTx) StoredTx -> Set (Id 'KTx) -> Set (Id 'KTx) -> Bool -> Set (Id 'KTx)
descendants table tips covered noManifest = go Set.empty (concatMap childrenOf (toList tips) <> roots)
    where
        children =
            Map.fromListWith
                (<>)
                [(p, [t]) | (t, s) <- Map.toList table, p <- Map.keys (bodyParents (stxBody s))]
        childrenOf t = Map.findWithDefault [] t children
        roots = [t | noManifest, (t, s) <- Map.toList table, Map.null (bodyParents (stxBody s))]
        go found = \case
            [] -> found
            t : rest
                | t `Set.member` found || t `Set.member` covered -> go found rest
                | Just s <- Map.lookup t table
                , all (\p -> p `Set.member` tips || p `Set.member` found) (Map.keys (bodyParents (stxBody s))) ->
                    go (Set.insert t found) (childrenOf t <> rest)
                | otherwise -> go found rest


{- | Tx を一つ追記する。@expected@ は判断に使った状態の末端（帳簿の最初の Tx なら空、統合 Tx なら各系列の末端）。
新しい Manifest の seq と、確定した Tx の TxDigest を返す。
-}
appendTx
    :: KeyStore
    -> FilePath
    -> UUID
    -> [Id 'KTx]
    -> TxHeader
    -> [DomainEvent]
    -> IO (Either StoreError (Word64, TxDigest))
appendTx keys root peer expected header events =
    appendTxWithProofs keys root peer expected header events []


-- | 所有の証明（6.25.2）を伴う Tx を追記する。
appendTxWithProofs
    :: KeyStore
    -> FilePath
    -> UUID
    -> [Id 'KTx]
    -> TxHeader
    -> [DomainEvent]
    -> [PasskeyEvidence]
    -> IO (Either StoreError (Word64, TxDigest))
appendTxWithProofs keys = appendMigratedTx keys Nothing


appendMigratedTx
    :: KeyStore
    -> Maybe TxDigest
    -> FilePath
    -> UUID
    -> [Id 'KTx]
    -> TxHeader
    -> [DomainEvent]
    -> [PasskeyEvidence]
    -> IO (Either StoreError (Word64, TxDigest))
appendMigratedTx keys origin root peer expected header events proofs = guarded $ withLock root peer do
    loaded <- loadBook keys root peer
    case loaded of
        Left e -> pure (Left e)
        Right current -> do
            seed <- newSaltSeed
            fmap (\(_, number, digest) -> (number, digest))
                <$> appendLocked keys seed origin root peer current expected header events proofs


{- | 読み込んだ正本（@known@）に Tx を一つ追記し、追記した後の正本を返す（設計書 12.4）。@expected@ は判断に使った状態の末端。

ロックを取った後、正本の様子が @known@ を読み込んだときの様子（'StoreSnapshot'）と同じで、その末端が @expected@ と
同じなら、読み直さずに @known@ の検証済みの値で判断する。一つでも違えば（ほかのプロセスが書いた・判断の根拠が
@known@ でない）全件を読み直し、末端が @expected@ と違えば 'Stale' とする。判断と書込の手順は 'appendTx' と同じ。
@seed@ は抹消できる値のソルトのもと（利用者が承認した内容と同じものを保存するため、承認したときの値を受け取る。9.15.3）。
-}
appendKnown
    :: KeyStore
    -> SaltSeed
    -> FilePath
    -> UUID
    -> StoredBook
    -> [Id 'KTx]
    -> TxHeader
    -> [DomainEvent]
    -> [PasskeyEvidence]
    -> IO (Either StoreError (StoredBook, Word64, TxDigest))
appendKnown keys seed root peer known expected header events proofs = guarded $ withLock root peer do
    observed <- observe root peer
    current <-
        if describes (storedSnapshot known) observed (sort expected) && storedTips known == sort expected
            then pure (Right known)
            else loadBook keys root peer
    case current of
        Left e -> pure (Left e)
        Right book -> appendLocked keys seed Nothing root peer book expected header events proofs


{- | ロックの中で、@current@ を判断の根拠にして Tx を一つ追記する。追記した後の正本も返す。
更新された鍵がまだ届いていなければ、古い鍵では書かずに断る（CR4）。
-}
appendLocked
    :: KeyStore
    -> SaltSeed
    -> Maybe TxDigest
    -> FilePath
    -> UUID
    -> StoredBook
    -> [Id 'KTx]
    -> TxHeader
    -> [DomainEvent]
    -> [PasskeyEvidence]
    -> IO (Either StoreError (StoredBook, Word64, TxDigest))
appendLocked keys seed origin root peer current expected header events proofs =
    awaitsRenewedKey keys repository peer recorded >>= \case
        True -> pure (Left (StoreFailed RenewedKeyNotArrived))
        False ->
            appendUnder keys seed origin root peer current expected header events proofs >>= traverse \(stored, number, digest) -> do
                packed <- packStored root
                -- 置き場所が変わったので、次の追記が読み直さずに済むよう様子を取り直す（ロックの中なので、ほかに書いたものはない）
                after <- if packed then Just <$> observe root peer else pure Nothing
                let
                    settled = case after of
                        Just o | storedSnapshot stored /= Unobserved -> stored {storedSnapshot = snapshotOf o (storedTips stored)}
                        _ -> stored
                pure (settled, number, digest)
    where
        Id repository = txBook header
        recorded = membershipDataKeyVersion (bookMembership (storedState current))


{- | たまったばらのオブジェクトを Pack にまとめる。まとめたら真を返す。書込は既に確定しているので、まとめられなくても
失敗にしない（ばらのままでも読める。次の書込でもう一度試す）。
-}
packStored :: FilePath -> IO Bool
packStored root = either (const True) id <$> try @IOException (packLoose packCapacity root)


-- | 'appendLocked' のうち、鍵を確かめた後の判断と書込。
appendUnder
    :: KeyStore
    -> SaltSeed
    -> Maybe TxDigest
    -> FilePath
    -> UUID
    -> StoredBook
    -> [Id 'KTx]
    -> TxHeader
    -> [DomainEvent]
    -> [PasskeyEvidence]
    -> IO (Either StoreError (StoredBook, Word64, TxDigest))
appendUnder keys seed origin root peer current expected header events proofs
    | Just repository <- storedBookId current
    , repository /= txBook header =
        pure (Left (StoreFailed RepositoryMismatch))
    | not (null (reportProblems (storedReport current))) =
        pure (Left (Unhealthy (reportProblems (storedReport current))))
    | storedTips current /= sort expected = pure (Left (Stale (sort expected) (storedTips current)))
    | txId header `Map.member` storedTxs current = pure (Left (AlreadyStored (txId header)))
    | otherwise = do
        let
            digestOf t = stxDigest <$> Map.lookup t (storedTxs current)
            epochBefore = membershipEpoch (bookMembership (storedState current))
            epochAfter =
                membershipEpoch
                    ( bookMembership
                        ( recordTransaction
                            header
                            (foldl' applyEvent (storedState current) events)
                        )
                    )
        case (encodeTxBodyWithProofs digestOf peer epochBefore header events proofs, nextState) of
            (Left missing, _) -> pure (Left (Stale (sort expected) [missing]))
            (_, Left e) -> pure (Left (StoreReplay e))
            (Right originalBody, Right state) -> do
                ids <- newIdSupply
                let
                    sealedBody = sealBody seed (recordMigration origin originalBody)
                    body = signedBody sealedBody
                    book = txBook header
                    objectId = ids 0
                    final = objectPath root objectId
                    digest = sha256 (LBS.toStrict (canonicalJson body))
                    parents = Set.fromList (txParents (txLink header))
                    tips =
                        Map.insert (txId header) digest $
                            Map.fromList
                                [ (t, stxDigest s)
                                | t <- storedTips current
                                , t `Set.notMember` parents
                                , Just s <- [Map.lookup t (storedTxs current)]
                                ]
                    before = maybe 0 (manifestSeq . fst) (storedManifest current)
                    next = max before (Map.findWithDefault 0 peer (storedSeen current)) + 1
                    manifest =
                        Manifest
                            peer
                            epochAfter
                            next
                            (snd <$> storedManifest current)
                            tips
                            (Map.size (storedTxs current) + 1)
                            (txRecordedAt header)
                    txBody =
                        TxBody
                            header
                            peer
                            epochBefore
                            (Map.fromList [(p, d) | p <- toList parents, Just d <- [digestOf p]])
                            events
                            proofs
                            origin
                    stored =
                        StoredTx
                            txBody
                            digest
                            objectId
                            (sealedCount sealedBody)
                            Set.empty
                            (challengeOf txBody body)
                    txs = Map.insert (txId header) stored (storedTxs current)
                    seen = Map.insert peer next (storedSeen current)
                lineage <- either (fail . show) pure (extendLineage parents)
                sealed <- sealVerified keys peer objectId book "Tx" sealedBody >>= either fail pure
                sealedManifest <- sealManifest keys book (ids 1) manifest >>= either fail pure
                when (Map.null (storedTxs current) && null (reportUnreachable (storedReport current))) $
                    saveIdentityWithOrganization
                        root
                        book
                        ( case [org | MembershipEvent (OrganizationCreated org _ _ _ _) <- events] of
                            org : _ -> Just org
                            [] -> Nothing
                        )
                writeDurably root False final sealed
                -- ここから先で失敗しても、Tx は既に確定している（9.5.1）。失敗と答えると、利用者が同じ記録をもう一度作る。
                -- 目録に含めていない Tx として返し、次の書込で含める
                listed <- try @IOException (commitManifest keys root book seen manifest sealedManifest)
                -- 書いたものから様子を作る（ロックの中なので、ほかに書いたものはない）。読み込んだ様子と結び付いて
                -- いない正本なら、様子も結び付けない（次の追記で読み直す）
                let
                    tipsAfter = sort (toList (lineageTips lineage))
                    recorded =
                        current {
                            storedBookId = Just book
                            , storedTxs = txs
                            , storedLineage = Just lineage
                            , storedState = state
                            }
                pure . Right $ case listed of
                    Left _ ->
                        ( recorded {
                            storedReport =
                                (storedReport current) {reportPending = reportPending (storedReport current) <> [txId header]}
                            , storedSnapshot = Unobserved
                            }
                        , before
                        , digest
                        )
                    Right seenBytes ->
                        ( recorded {
                            storedManifest = Just (manifest, hashOf book manifest)
                            , storedSeen = seen
                            , -- 中断で残っていた Tx も、新しい Manifest に含めた
                              storedReport = (storedReport current) {reportPending = [], reportRollback = Nothing}
                            , storedSnapshot = case storedSnapshot current of
                                StoreSnapshot written _ _ _ ->
                                    StoreSnapshot
                                        (Set.insert final written)
                                        (Just (LBS.toStrict sealedManifest))
                                        (SeenBytes seenBytes)
                                        tipsAfter
                                Unobserved -> Unobserved
                            }
                        , next
                        , digest
                        )
    where
        nextState = replayTransaction header events (storedState current)
        -- 親が末端のすべてなら、新しい Tx は線形化の最後に来る。そうでなければ線形化し直す
        extendLineage parents = case storedLineage current of
            Just lineage
                | parents == Set.fromList (toList (lineageTips lineage)) ->
                    Right (Lineage (lineageOrder lineage <> [header]) (txId header :| []))
            Nothing | Set.null parents -> Right (Lineage [header] (txId header :| []))
            _ ->
                linearize
                    (header : [bodyHeader (stxBody t) | t <- Map.elems (storedTxs current)])
