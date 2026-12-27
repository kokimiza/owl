{-# LANGUAGE MultiWayIf #-}

-- | Tx の追記と、保存オブジェクトのまとめ。
module Infrastructure.Store.Tx.Append
    ( appendTx
    , appendTxWithProofs
    , appendMigratedTx
    , appendKnown
    , appendLocked
    , packStored
    , appendUnder
    )
where

import Control.Exception (IOException, try)
import Control.Monad (when)
import Data.Bifunctor (first)
import Data.Foldable (toList)
import Data.List (sort)
import Data.List.NonEmpty (NonEmpty (..))
import Data.UUID.Types (UUID)
import Data.Word (Word64)

import Data.ByteString.Lazy qualified as LBS
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Domain.Actor.Registry (PasskeyEvidence)
import Domain.Book
import Domain.Book.State (recordTransaction)
import Domain.Book.TxHistory (replay, replayUpTo)
import Domain.Event (DomainEvent (..))
import Domain.Membership (MembershipEvent (..), membershipDataKeyVersion, membershipEpoch)
import Domain.Shared.Digest (TxDigest, sha256)
import Domain.Shared.Id (Id (..), Kind (KTx))
import Infrastructure.Codec (TxBody (..), canonicalJson, encodeTxBodyWithProofs, recordMigration)
import Infrastructure.Codec.Redactable
    ( SaltSeed
    , SealedBody (..)
    , newSaltSeed
    , sealBody
    , sealedCount
    )
import Infrastructure.Crypto.KeyStore (KeyStore)
import Infrastructure.IdGen (newIdSupply)
import Infrastructure.Store.Identity (saveIdentityWithOrganization)
import Infrastructure.Store.Layout
import Infrastructure.Store.Manifest
import Infrastructure.Store.Object (awaitsRenewedKey, maxObjectBytes, objectPath, sealVerified)
import Infrastructure.Store.Pack (largeObject, packCapacity, packLarge, packLoose)
import Infrastructure.Store.Tx.Assemble
import Infrastructure.Store.Tx.Load
import Infrastructure.Store.Tx.Observation
import Infrastructure.Store.Tx.Stored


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
更新された鍵がまだ届いていなければ、古い鍵では書かずに断る（CR4）。復旧の記録だけは待たない。鍵を配れる端末が残って
いないときに使うもので、待つと復旧できなくなる。会計の内容は含まない（9.8.5）。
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
        True | not isRecovery -> pure (Left (StoreFailed RenewedKeyNotArrived))
        _ ->
            appendUnder keys seed origin root peer current expected header events proofs >>= traverse \(stored, number, digest) -> do
                packed <- packStored root [stxObject tx | Just tx <- [Map.lookup (txId header) (storedTxs stored)]]
                -- 置き場所が変わったので、次の追記が読み直さずに済むよう様子を取り直す（ロックの中なので、ほかに書いたものはない）
                after <- if packed then Just <$> observe root peer else pure Nothing
                let
                    settled = case after of
                        Just o | storedSnapshot stored /= Unobserved -> stored {storedSnapshot = snapshotOf o (storedTips stored)}
                        _ -> stored
                pure (settled, number, digest)
    where
        Id repository = txBook header
        isRecovery = or [True | MembershipEvent OwnerRecovered {} <- events] && all isAdministrative events
        isAdministrative = \case
            MembershipEvent _ -> True
            ActorEvent _ -> True
            _ -> False
        recorded = membershipDataKeyVersion (bookMembership (storedState current))


{- | いま書いたオブジェクト（@written@）のうち大きいものと、たまったばらのオブジェクトを Pack にまとめる。まとめたら真を返す。書込は既に確定しているので、まとめられなくても
失敗にしない（ばらのままでも読める。次の書込でもう一度試す）。
-}
packStored :: FilePath -> [UUID] -> IO Bool
packStored root written =
    either (const True) id
        <$> try @IOException ((||) <$> packLarge largeObject root written <*> packLoose packCapacity root)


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
    | Left e <- judgedOn = pure (Left e)
    | Right basis <- judgedOn = do
        let
            digestOf t = stxDigest <$> Map.lookup t (storedTxs current)
            -- Tx の Epoch は、その祖先（分岐していれば自端末の系列）で決まる
            epochBefore = membershipEpoch (bookMembership basis)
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
            (_, Left e) -> pure (Left e)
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
                            Set.empty
                            (challengeOf txBody body)
                    txs = Map.insert (txId header) stored (storedTxs current)
                    seen = Map.insert peer next (storedSeen current)
                lineage <- either (fail . show) pure (extendLineage parents)
                sealed <- sealVerified keys peer objectId book "Tx" sealedBody >>= either fail pure
                if LBS.length sealed > fromIntegral maxObjectBytes
                    then pure (Left (TooLargeToSync (fromIntegral (LBS.length sealed)) maxObjectBytes))
                    else do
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
        -- 分岐が残っている間に続けるなら（9.5.2）、判断に使った状態は親の系列だけのもの。追記した後の状態は、照会のための
        -- 並び（9.3.3）で再生し直して、帳簿が開けることを確かめる
        extendsBranch = case txLink header of
            Follows parent | storedTips current /= [parent] -> Just parent
            _ -> Nothing
        history = storedHistory current
        judgedOn = case extendsBranch of
            Just parent -> first unreadableHistory (replayUpTo history parent)
            Nothing -> Right (storedState current)
        nextState = case extendsBranch of
            Just _ -> first unreadableHistory (replay ((header, events) : history))
            Nothing -> first StoreReplay (replayTransaction header events (storedState current))
        -- 親が末端のすべてなら、新しい Tx は線形化の最後に来る。そうでなければ線形化し直す
        extendLineage parents = case storedLineage current of
            Just lineage
                | parents == Set.fromList (toList (lineageTips lineage)) ->
                    Right (Lineage (lineageOrder lineage <> [header]) (txId header :| []))
            Nothing | Set.null parents -> Right (Lineage [header] (txId header :| []))
            _ ->
                linearize
                    (header : [bodyHeader (stxBody t) | t <- Map.elems (storedTxs current)])
