{- | 同期の受け渡しの実装（設計書 9.11、eyrie 設計書 11.5・11.10）。

帳簿の記録を挨拶と伝文でやり取りする。失効した相手には一覧・告知・原本・伝文を渡さず、接続を切る。
要求には、必ず要求した相手が付いている。
-}
module Infrastructure.Sync.Handler
    ( bookSyncHandler
    , claimLease
    , discoveryValue
    , sealEvidencePiece
    , openEvidencePiece
    , evidenceChunkSize
    )
where

import Control.Concurrent (forkIOWithUnmask, threadDelay)
import Control.Concurrent.MVar
    ( MVar
    , isEmptyMVar
    , modifyMVarMasked_
    , newEmptyMVar
    , newMVar
    , putMVar
    , readMVar
    )
import Control.Exception (finally)
import Control.Monad (filterM, void, when)
import Data.ByteString (ByteString)
import Data.Foldable (traverse_)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import Data.Maybe (isJust, isNothing)
import Eyrie (ShareFailure (..), Warning (ErasureUnchecked), commitIdBytes, localStore, summary)

import Data.ByteArray qualified as BA
import Data.ByteString qualified as BS
import Data.Set qualified as Set
import Data.Text.Encoding qualified as TE
import Data.UUID.Types qualified as UUID
import Steady.Hash qualified as Hash

import Domain.Book (bookMembership)
import Domain.Book.Merge (mergeWaitMicrosFor)
import Domain.Membership
    ( currentMember
    , findAllMembers
    , memberPeer
    , memberRevokedAt
    , membershipOrganization
    )
import Domain.Shared.Actor (Actor)
import Domain.Shared.Id (Id (..))
import Infrastructure.Crypto.KeyStore (KeyStore)
import Infrastructure.Engine (SyncHandler (..))
import Infrastructure.Lineage.Attesting (Registration (..), registrationOf)
import Infrastructure.Lineage.Chronicle (Chronicle (..))
import Infrastructure.Lineage.Exchange (answering, greeting, receiving, settling)
import Infrastructure.Lineage.OriginalErasure (recordPeerReceipt)
import Infrastructure.Lineage.Recording
    ( Notice (MergeFailed, StorageNotice)
    , OpenLineage (..)
    , Trouble (..)
    , noticed
    , noticesOf
    )
import Infrastructure.OpenBook.Session (OpenBook (..), openBook)
import Infrastructure.OpenBook.Session.Lineage (deskFor, lineageIn, noticeChecks, recordFolder)
import Infrastructure.Store.Identity (loadIdentity)
import Infrastructure.Store.Layout (withLock)
import Infrastructure.Sync.Handler.Evidence
import Infrastructure.Sync.Handler.Lease
import Infrastructure.Sync.Handler.Piece
import Infrastructure.Sync.Store (mergeIfPossible)


-- | mDNS に載せる不透明な組織の値。組織 ID そのものは載せない（9.10.1）。
discoveryValue :: KeyStore -> FilePath -> UUID.UUID -> Actor -> IO (Maybe ByteString)
discoveryValue keys root peer actor = do
    opened <- openBook keys peer actor root
    pure case opened of
        Right b
            | Just (Id org) <- membershipOrganization (bookMembership (openedState b)) ->
                Just (BA.convert (Hash.hashWith Hash.SHA256 (TE.encodeUtf8 ("owl/discovery/1" <> UUID.toText org))))
        _ -> Nothing


{- | やり取りの途中で抱えるもの。注意は、伝文ごとに開き直しても消えないよう蓄積する。
統合の待ちは、伝文が届くたびに数え直す。
-}
data ExchangeState = ExchangeState {
    heldNotices :: IORef [Notice]
    , exchangeGeneration :: IORef Int
    , settlingScheduled :: IORef Bool
    , settlingWorkers :: MVar [MVar ()]
    }


bookSyncHandler :: KeyStore -> FilePath -> UUID.UUID -> Actor -> IO SyncHandler
bookSyncHandler keys root peer actor = do
    state <- ExchangeState <$> newIORef [] <*> newIORef 0 <*> newIORef False <*> newMVar []
    pure
        SyncHandler {
            syncInventory = \from -> ([],) <$> maybe (pure False) refused from
            , syncObject = \from _ -> (Nothing,) <$> refused from
            , syncManifest = \from -> (Nothing,) <$> refused from
            , syncReceived = \from _ _ -> refused from
            , syncReceivedManifest = \from _ -> refused from
            , syncGreeting = greetingFrom state
            , syncParcel = parcelFrom state
            , syncEvidence = serveEvidence keys root peer actor
            , syncEvidenceChunk = const (pure ())
            , syncEvidenceFailed = \_ _ _ -> pure ()
            , syncAuthenticated = greetingFor
            , syncRevoked = revokedPeers
            , syncAnnouncement = announcement
            , syncLeaseAnnounced = receiveLease keys root peer actor
            , syncNotices = noticeChecks <$> readIORef (heldNotices state)
            , syncSettled = const (pure True)
            , syncDrain = readMVar (settlingWorkers state) >>= traverse_ readMVar
            }
    where
        openedRecord = do
            identity <- loadIdentity root
            lineage <- lineageIn keys peer root False
            pure case (identity, lineage) of
                (Right (Just book), Right (Just (held, chronicle, _))) ->
                    Just (book, held, chronicle)
                _ -> Nothing

        -- 登録が写しにない相手は、失効した相手とは分ける。
        refused peer' = refusedIn peer' <$> openedRecord

        refusedIn peer' = \case
            Just (_, OpenLineage r _, _) -> registrationOf r (Id peer') == NotServedNow
            Nothing -> True

        accumulate state more =
            atomicModifyIORef' (heldNotices state) \held ->
                (foldl' adding held more, ())
            where
                adding held one
                    | one `elem` held = held
                    | otherwise = held <> [one]

        -- 認証が済んだ相手・更新を告知した相手へ、挨拶を送る。失効した相手には送らない。
        greetingFor peer' = do
            opened <- openedRecord
            case (refusedIn peer' opened, opened) of
                (False, Just (book, held, _)) ->
                    either (const Nothing) Just
                        <$> greeting (deskFor keys peer book) held
                _ -> pure Nothing

        -- 挨拶に答える。失効した相手には何も渡さず、接続を切る。
        greetingFrom state from hello = do
            opened <- openedRecord
            case opened of
                Nothing -> pure ([], False)
                Just (book, held, chronicle) -> do
                    parcels <- newIORef []
                    answered <-
                        answering
                            (deskFor keys peer book)
                            held
                            (Id from)
                            hello
                            (\parcel -> atomicModifyIORef' parcels (\held' -> (held' <> [parcel], ())))
                    case answered of
                        Right notices -> do
                            accumulate state notices
                            receipt <-
                                recordPeerReceipt
                                    (localStore (recordFolder root))
                                    (deskFor keys peer book)
                                    held
                                    chronicle
                                    (Id from)
                                    hello
                            case receipt of
                                Left _ -> accumulate state [StorageNotice (ErasureUnchecked 1)]
                                Right _ -> pure ()
                            scheduleSettling state
                            (,False) <$> readIORef parcels
                        Left (NotShared NotServed) -> pure ([], True)
                        Left _ -> pure ([], False)

        -- 伝文を受け取る。失効した相手からは受け取らず、接続を切る。
        parcelFrom state from bytes = do
            opened <- openedRecord
            case (refusedIn from opened, opened) of
                (True, _) -> pure True
                (_, Nothing) -> pure False
                (_, Just (book, held, _)) -> do
                    heldNotices' <- readIORef (heldNotices state)
                    locked <-
                        withLock root peer $
                            Right
                                <$> receiving
                                    (deskFor keys peer book)
                                    (localStore (recordFolder root))
                                    (noticed heldNotices' held)
                                    bytes
                    case either (const (Left (NotShared NotServed))) id locked of
                        Right lineage -> do
                            accumulate state (noticesOf lineage)
                            scheduleSettling state
                            pure False
                        Left (NotShared NotServed) -> pure True
                        Left _ -> pure False

        {- \| やり取りの後の始末と統合を、待ちの後に行う（11.10）。

        伝文が届くたびに世代を進め、待ちの間に届いたら待ち直す。始末は伝文の途中では行わない。
        -}
        scheduleSettling state = do
            generation <-
                atomicModifyIORef' (exchangeGeneration state) \n -> (n + 1, n + 1)
            already <-
                atomicModifyIORef' (settlingScheduled state) \scheduled -> (True, scheduled)
            -- 待ちが解けた後、統合中にも次の待ちが始まる。実行中の分も追跡する。
            when (not already) $ modifyMVarMasked_ (settlingWorkers state) \workers -> do
                active <- filterM isEmptyMVar workers
                done <- newEmptyMVar
                void $ forkIOWithUnmask \unmask ->
                    unmask (waitThenSettle state generation) `finally` putMVar done ()
                pure (done : active)

        waitThenSettle state generation = do
            wait <- mergeWait
            threadDelay wait
            current <- readIORef (exchangeGeneration state)
            if current /= generation
                then waitThenSettle state current
                else do
                    atomicModifyIORef' (settlingScheduled state) (const (False, ()))
                    settleNow state

        mergeWait = do
            opened <- openedRecord
            pure case opened of
                Just (_, _, chronicle) ->
                    mergeWaitMicrosFor (Id peer) (bookMembership (chronicled chronicle))
                Nothing -> 2000000

        settleNow state = do
            opened <- openedRecord
            case opened of
                Nothing -> pure ()
                Just (book, held, _) -> do
                    heldNotices' <- readIORef (heldNotices state)
                    locked <-
                        withLock root peer $
                            Right
                                <$> settling
                                    (deskFor keys peer book)
                                    (localStore (recordFolder root))
                                    (noticed heldNotices' held)
                    case locked of
                        Right lineage -> accumulate state (noticesOf lineage)
                        Left _ -> accumulate state [MergeFailed]
                    mergeIfPossible keys root peer >>= \case
                        Right (_, notices) -> accumulate state notices
                        Left _ -> accumulate state [MergeFailed]

        -- 失効した相手の一覧。接続を切るために、定期的に尋ねられる。
        revokedPeers = do
            opened <- openBook keys peer actor root
            pure case opened of
                Left _ -> []
                Right session ->
                    let
                        membership = bookMembership (openedState session)
                    in
                        [ unId (memberPeer member)
                        | member <- findAllMembers membership
                        , isJust (memberRevokedAt member)
                        , isNothing (currentMember (memberPeer member) membership)
                        , memberPeer member /= Id peer
                        ]
            where
                unId (Id u) = u

        -- 自端末の更新の告知には、持っている記録の件数と要約を使う。
        announcement = do
            opened <- openedRecord
            pure case opened of
                Just (_, OpenLineage r _, _) ->
                    let
                        held = summary r
                    in
                        Just
                            ( fromIntegral (Set.size held)
                            , BA.convert
                                ( Hash.hashWith
                                    Hash.SHA256
                                    (BS.concat (map commitIdBytes (Set.toAscList held)))
                                )
                            )
                Nothing -> Nothing
