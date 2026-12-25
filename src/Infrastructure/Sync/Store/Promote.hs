-- | 検証を終えたオブジェクトの正本への昇格（9.11.6）。
module Infrastructure.Sync.Store.Promote
    ( Promotion (..)
    , promoteQuarantine
    , NextPass (..)
    , promoteOnce
    , promoteReady
    , receivedTx
    , refusedAdmission
    , writePromoted
    )
where

import Control.Monad (forM, unless, void, when)
import Data.Foldable (for_, toList)
import Data.List (partition)
import Data.Time.Clock (getCurrentTime)
import Data.UUID.Types (UUID)
import System.Directory (doesFileExist, removeFile)

import Data.ByteString.Lazy qualified as LBS
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Domain.Actor.RecordedEvents (ActorRefusal (..))
import Domain.Book
import Domain.Book.Admission
import Domain.Book.Revocation (beyondRevocation)
import Domain.Book.State (recordTransaction)
import Domain.Event (DomainEvent (..))
import Infrastructure.ActorValidation
    ( validateActorTx
    )
import Infrastructure.Codec (TxBody (..), authoredTx)
import Infrastructure.Crypto.KeyStore (KeyStore)
import Infrastructure.IdGen (newIdSupply)
import Infrastructure.Membership (adoptKeys, signingEpoch)
import Infrastructure.Store.Layout (StoreError (..), guarded, withLock, writeDurably)
import Infrastructure.Store.Manifest (Manifest (..), commitManifest, sealManifest)
import Infrastructure.Store.Object (objectPath)
import Infrastructure.Store.Tx
    ( StoredBook (..)
    , StoredTx (..)
    , challengeValue
    , eraseDeclaredLocked
    , loadBook
    , packStored
    , storedTips
    )
import Infrastructure.Sync.Store.Classify
import Infrastructure.Sync.Store.Inventory
import Infrastructure.Sync.Store.Quarantine


-- | 昇格の結果。件数と、競合で統合できなかった理由。
data Promotion = Promotion {
    promotedCount :: Int
    , promotionWaiting :: Int
    , promotionRejected :: Int
    }
    deriving stock (Eq, Show)


{- | Quarantine のすべてを検証し、合格したものを親から順に正本へ移す。
分岐の統合は、受信が落ち着いてから 'mergeIfPossible' で判断する（9.11.7）。

昇格した構成員の変更・鍵が、待っている記録を検証できるようにすることがある。最後の一つを受け取った後には次の契機が
ないので、新しい構成員・鍵が届かなくなるまで繰り返す（親を待つ記録は、一巡の中で親から順に判定する）。
-}
promoteQuarantine :: KeyStore -> FilePath -> UUID -> IO (Either StoreError Promotion)
promoteQuarantine keys root peer = guarded $ withLock root peer (go False (Promotion 0 0 0) <* packStored root)
    where
        go adopting sofar =
            promoteOnce keys root peer adopting >>= \case
                Left e -> pure (Left e)
                Right (pass, next) -> do
                    let
                        total = pass {promotedCount = promotedCount sofar + promotedCount pass}
                    case next of
                        AdoptKeys -> go True total
                        Settled -> pure (Right total)


-- | 一巡の後にすること。
data NextPass
    = -- | 正本に加わった構成員・鍵を鍵の置き場に加えてから、もう一巡する
      AdoptKeys
    | Settled


-- | Quarantine の一巡。@adopting@ なら、先に正本の構成員・鍵を鍵の置き場に加える。
promoteOnce
    :: KeyStore -> FilePath -> UUID -> Bool -> IO (Either StoreError (Promotion, NextPass))
promoteOnce keys root peer adopting = do
    loaded <- loadBook keys root peer
    case loaded of
        Left e -> pure (Left e)
        Right stored -> case storedBookId stored of
            Nothing -> pure (Right (Promotion 0 0 0, Settled))
            Just book -> do
                when adopting $
                    adoptKeys keys book peer (bookMembership (storedState stored)) (storedKeyEnvelopes stored)
                items <- listQuarantine root
                classified <- forM items \q ->
                    if quarantinedReason q == Just EquivocationReason
                        then pure (Left EquivocationReason)
                        else classify keys root peer book stored q
                let
                    accepted = [(q, c) | (q, Right c) <- zip items classified]
                    -- 失効の境界の外にある、失効した端末の Tx（6.22.2、DEC-043）
                    beyond =
                        beyondRevocation
                            (map (authoredTx . stxBody) (Map.elems (storedTxs stored)))
                            [authoredTx (stxBody tx) | (_, Candidate _ _ (CandidateTx tx)) <- accepted]
                    outside = \case
                        Candidate _ _ (CandidateTx tx) -> txId (bodyHeader (stxBody tx)) `Set.member` beyond
                        _ -> False
                    ready = [c | (_, c) <- accepted, not (outside c)]
                    rejected =
                        [(q, r) | (q, Left r) <- zip items classified, not (waiting r)]
                            <> [(q, RevokedPeer) | (q, c) <- accepted, outside c]
                    waitingItems = [(q, r) | (q, Left r) <- zip items classified, waiting r]
                for_ (rejected <> waitingItems) \(q, reason) ->
                    writeMeta root q {quarantinedReason = Just reason}
                (promoted, stillWaiting, domainRejected) <- promoteReady keys root peer book stored ready
                for_ (domainRejected <> stillWaiting) \(c, reason) ->
                    case filter ((== candidateObject c) . quarantinedObject) items of
                        q : _ -> writeMeta root q {quarantinedReason = Just reason}
                        [] -> pure ()
                -- 届いた宣言に従って、この端末の値も消す。消せなければ、次に開いたときに消す
                when (promoted > 0) (void (eraseDeclaredLocked keys root peer))
                let
                    -- 前回の昇格の後、鍵を加える前に止まっていれば、鍵を待つ記録として現れる
                    keysMissing = not adopting && any ((== AwaitingKey) . snd) waitingItems
                    next
                        | promoted > 0 && any bringsKeys ready || keysMissing = AdoptKeys
                        | otherwise = Settled
                pure
                    ( Right
                        ( Promotion {
                            promotedCount = promoted
                            , promotionWaiting = length waitingItems + length stillWaiting
                            , promotionRejected = length rejected + length domainRejected
                            }
                        , next
                        )
                    )
    where
        waiting = (`elem` [AwaitingParent, AwaitingKey, AwaitingMembership])
        bringsKeys c = case candidateKind c of
            CandidateKeyEnvelope _ -> True
            CandidateTx tx -> or [True | MembershipEvent _ <- toList (bodyEvents (stxBody tx))]
            _ -> False


{- | 親がそろったものから順に昇格する。検証に落ちたものは理由を、親待ちのものはそのまま返す。
同じ Tx の重複は書かずに捨て、同じ Tx ID で内容が違うものは Equivocation として残す（9.3.4）。
-}
promoteReady
    :: KeyStore
    -> FilePath
    -> UUID
    -> BookId
    -> StoredBook
    -> [Candidate]
    -> IO (Int, [(Candidate, QuarantineReason)], [(Candidate, QuarantineReason)])
promoteReady keys root peer book stored candidates = do
    unless (null toWrite) (writePromoted keys root peer book stored toWrite)
    for_ accepted \c -> do
        removeFile (quarantinePath root (candidateObject c))
        exists <- doesFileExist (quarantineMetaPath root (candidateObject c))
        when exists (removeFile (quarantineMetaPath root (candidateObject c)))
    pure (length [c | c <- toWrite, notDuplicate c], waiting, rejected)
    where
        judged =
            admitReceived
                (\ancestor (_, tx) -> validateActorTx ancestor (challengeValue tx) (stxBody tx))
                (receivedTx <$> storedTxs stored)
                [((c, tx), receivedTx tx) | c@Candidate {candidateKind = CandidateTx tx} <- candidates]
        others = filter (not . isTx) candidates
        toWrite = others <> [c | ((c, _), _, Right Admitted) <- judged]
        accepted = others <> [c | ((c, _), _, Right _) <- judged]
        (waiting, rejected) =
            partition
                ((`elem` [AwaitingParent, AwaitingRedaction]) . snd)
                [(c, refusedAdmission r) | ((c, _), _, Left r) <- judged]
        isTx c = case candidateKind c of CandidateTx _ -> True; _ -> False
        notDuplicate c = case candidateKind c of CandidateDuplicate -> False; _ -> True


receivedTx :: StoredTx -> ReceivedTx
receivedTx tx =
    ReceivedTx {
        receivedAuthored = authoredTx (stxBody tx)
        , receivedDigest = stxDigest tx
        , receivedParents = bodyParents (stxBody tx)
        , receivedErased = stxErased tx
        }


-- | 受け入れない理由の、隔離の理由への対応。
refusedAdmission :: AdmissionRefusal -> QuarantineReason
refusedAdmission = \case
    ParentNotAdmitted -> AwaitingParent
    ErasureNotDeclared -> AwaitingRedaction
    ConflictingContent -> EquivocationReason
    BrokenGraph -> DagViolation
    NotReplayable -> DomainViolation
    ActorRefused refusal -> case refusal of
        InvalidApproval -> ApprovalInvalid
        InvalidSession -> SessionInvalid
        InvalidCredentialProof -> CredentialProofInvalid
        MissingApproval -> ApprovalRequired
        ActorRejected _ -> Unauthorized


writePromoted :: KeyStore -> FilePath -> UUID -> BookId -> StoredBook -> [Candidate] -> IO ()
writePromoted keys root peer book stored promoted = do
    for_ promoted \c -> case candidateKind c of
        CandidateDuplicate -> pure ()
        CandidateAttestation ->
            writeDurably
                root
                False
                (attestationPath root (candidateObject c))
                (LBS.fromStrict (candidateBytes c))
        _ ->
            syncObjectBytes root (candidateObject c) >>= \held ->
                -- 前に Manifest を書く前に止まっていれば、同じものが既にある
                unless (held == Just (candidateBytes c)) $
                    writeDurably root False (objectPath root (candidateObject c)) (LBS.fromStrict (candidateBytes c))
    let
        newTxs = [tx | c <- promoted, CandidateTx tx <- [candidateKind c]]
    -- 更新された鍵がまだ届いていなくても Manifest は書く（持っている版で。9.8.4）。末端に入れなければ、昇格した分岐が正本から外れる
    unless (null newTxs) do
        now <- getCurrentTime
        ids <- newIdSupply
        let
            parents = Set.fromList (concatMap (Map.keys . bodyParents . stxBody) newTxs)
            tips =
                Map.fromList
                    ( [ (t, stxDigest s)
                      | t <- storedTips stored
                      , t `Set.notMember` parents
                      , Just s <- [Map.lookup t (storedTxs stored)]
                      ]
                        <> [ (txId (bodyHeader (stxBody tx)), stxDigest tx)
                           | tx <- newTxs
                           , txId (bodyHeader (stxBody tx)) `Set.notMember` parents
                           ]
                    )
            before = maybe 0 (manifestSeq . fst) (storedManifest stored)
            seen = storedSeen stored
            next = max before (Map.findWithDefault 0 peer seen) + 1
            -- 昇格した Tx を反映した後の Epoch で署名する
            promotedState =
                foldl'
                    ( \st tx -> recordTransaction (bodyHeader (stxBody tx)) (foldl' applyEvent st (bodyEvents (stxBody tx)))
                    )
                    (storedState stored)
                    newTxs
            manifest epoch =
                Manifest
                    peer
                    epoch
                    next
                    (snd <$> storedManifest stored)
                    tips
                    (Map.size (storedTxs stored) + length newTxs)
                    now
        epoch <- signingEpoch keys root peer book (bookMembership promotedState)
        sealed <- sealManifest keys book (ids 0) (manifest epoch) >>= either fail pure
        void (commitManifest keys root book (Map.insert peer next seen) (manifest epoch) sealed)
