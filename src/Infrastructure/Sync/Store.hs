{- | 同期で受け取ったオブジェクトの Quarantine・検証・正本への昇格（設計書 9.11.3・9.11.4・9.11.6）。

受信した暗号化オブジェクトはまず @.owl/quarantine/@ に置き、Haskell が
形式・帳簿・復号・正規化・署名・Membership・スキーマ・Tx DAG・ドメインを検証してから
正本（@store/objects/@）へ移す。失敗したものは理由とともに残し、正本には入れない。
親や Membership の Tx がまだ届いていないものは待ち、届いたときに再び検証する。
-}
module Infrastructure.Sync.Store
    ( QuarantineReason (..)
    , Quarantined (..)
    , Promotion (..)
    , quarantineDir
    , attestationsDir
    , receiveObject
    , beyondRevocation
    , promoteQuarantine
    , listQuarantine
    , discardQuarantine
    , syncInventory
    , syncObjectBytes
    , manifestReply
    , receiveManifestReply
    , ownManifestBytes
    , receiveManifest
    , mergeIfPossible
    , mergeInTurn
    , quietRoundsFor
    , syncConflicts
    , resolveConflict
    , ResolveFailure (..)
    , attestationFor
    )
where

import Control.Exception (IOException, try)
import Control.Monad (foldM, forM, unless, void, when)
import Control.Monad.Except (ExceptT (..), liftEither, runExceptT, throwError, withExceptT)
import Control.Monad.IO.Class (liftIO)
import Crypto.Error (CryptoFailable (..))
import Data.Aeson (Value, object, (.:), (.=))
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.Either (isRight, rights)
import Data.Foldable (fold, for_, toList)
import Data.List (sort)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (fromMaybe, isJust, mapMaybe)
import Data.Set (Set)
import Data.Text (Text)
import Data.Time.Clock (UTCTime, getCurrentTime)
import Data.Time.LocalTime (utc)
import Data.Traversable (for)
import Data.UUID.Types (UUID)
import Data.Word (Word64)
import System.Directory
    ( doesDirectoryExist
    , doesFileExist
    , listDirectory
    , removeFile
    )
import System.FilePath (dropExtension, takeExtension, takeFileName, (</>))

import Crypto.PubKey.Ed25519 qualified as Ed
import Data.Aeson qualified as Aeson
import Data.Aeson.Types qualified as AesonTypes
import Data.ByteString qualified as BS
import Data.ByteString.Builder qualified as Builder
import Data.ByteString.Lazy qualified as LBS
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T
import Data.UUID.Types qualified as UUID

import Application.Command.Env (CommandEnv (..), mkIdSupply)
import Application.Command.Merge
    ( ConflictReport
    , MergeError (..)
    , Merged (..)
    , conflictReport
    , mergeBranchesWithDigests
    , resolveBranches
    )
import Domain.Actor (policyAt)
import Domain.Actor.Approval (ActorClaim (..))
import Domain.Book
import Domain.Book.State (recordTransaction)
import Domain.Event (DomainEvent (..))
import Domain.Membership
    ( Member
    , MembershipEvent (..)
    , MembershipState
    , Permission (..)
    , currentMember
    , findAllMembers
    , hasPermissionAt
    , memberPeer
    , memberSigningKey
    , memberSigningKeyBytes
    , membershipDataKeyVersion
    , membershipEpoch
    , membershipOrganization
    , validAt
    )
import Domain.Shared.Actor (Actor (..))
import Domain.Shared.Digest (TxDigest, sha256)
import Domain.Shared.Epoch (Epoch (..))
import Domain.Shared.Id (Id (..), Kind (KPeer, KTx))
import Infrastructure.ActorValidation
    ( ActorValidationError (..)
    , validateActorTx
    )
import Infrastructure.Codec
    ( TxBody (..)
    , approvalDigest
    , canonicalJson
    , decodeTxBody
    , encodeTxBody
    , isUnsupported
    )
import Infrastructure.Codec.Redactable (plainBody)
import Infrastructure.Crypto (verifyBody)
import Infrastructure.Crypto.KeyStore (KeyStore)
import Infrastructure.IdGen (generateId, newIdSupply)
import Infrastructure.Membership (adoptKeys, signingEpoch)
import Infrastructure.Presence (ApprovalFailure (..), Presence (..), chooseApprover, obtainApproval)
import Infrastructure.Store.Identity (loadIdentity)
import Infrastructure.Store.KeyEnvelope
    ( KeyEnvelope (..)
    , decodeKeyEnvelope
    , envelopeBody
    )
import Infrastructure.Store.Layout
    ( StoreError (..)
    , StoreReason (..)
    , guarded
    , localDir
    , readStrict
    , storeDir
    , withLock
    , writeDurably
    )
import Infrastructure.Store.Manifest
    ( Checkpoint (..)
    , Manifest (..)
    , commitManifest
    , manifestPath
    , readManifestBytes
    , saveCheckpoint
    , saveSeen
    , sealManifest
    )
import Infrastructure.Store.MergeAttestation
    ( MergeAttestation (..)
    , decodeMergeAttestation
    , encodeMergeAttestation
    )
import Infrastructure.Store.Object
    ( VerifiedObject
    , awaitsRenewedKey
    , decodeObject
    , encodeObject
    , objectFiles
    , objectPath
    , verifiedBody
    , verifiedBodyBytes
    , verifiedKind
    , verifyObject
    )
import Infrastructure.Store.Pack (packedBytes, packedIds)
import Infrastructure.Store.Tx
    ( LoadReport (..)
    , StoredBook (..)
    , StoredTx (..)
    , attestedTx
    , challengeValue
    , declaredValues
    , eraseDeclaredLocked
    , isCanonicalTx
    , loadBook
    , packStored
    , storedHistory
    , storedManifestBytes
    , storedTips
    )

import Domain.Actor.Registry qualified as ActorRegistry


-- | Quarantine の検証の失敗・待機の理由（9.11.6）。
data QuarantineReason
    = Malformed
    | UnsupportedVersion
    | ForeignRepository
    | Undecryptable
    | AwaitingKey
    | NonCanonical
    | InvalidSignature
    | RevokedPeer
    | Unauthorized
    | SchemaViolation
    | DagViolation
    | EquivocationReason
    | DomainViolation
    | DanglingReference
    | AwaitingParent
    | AwaitingMembership
    | -- | 承認の証拠が不正（6.25.4）
      ApprovalInvalid
    | -- | サインインのセッションが不正（6.25.3）
      SessionInvalid
    | -- | 所有の証明が欠けている・不正・余分（AU12）
      CredentialProofInvalid
    | -- | 承認必須の操作に承認がない（AU5）
      ApprovalRequired
    | -- | 値が欠けていて、それを抹消した宣言がまだ届いていない（9.15.3）
      AwaitingRedaction
    deriving stock (Eq, Show)


data Quarantined = Quarantined {
    quarantinedObject :: UUID
    , quarantinedFrom :: Maybe UUID
    , quarantinedReason :: Maybe QuarantineReason
    , quarantinedAt :: Maybe UTCTime
    }
    deriving stock (Eq, Show)


-- | 昇格の結果。件数と、競合で統合できなかった理由。
data Promotion = Promotion {
    promotedCount :: Int
    , promotionWaiting :: Int
    , promotionRejected :: Int
    }
    deriving stock (Eq, Show)


quarantineDir, attestationsDir :: FilePath -> FilePath
quarantineDir root = localDir root </> "quarantine"
attestationsDir root = storeDir root </> "attestations"


quarantinePath :: FilePath -> UUID -> FilePath
quarantinePath root objectId = quarantineDir root </> (UUID.toString objectId <> ".owl")


quarantineMetaPath :: FilePath -> UUID -> FilePath
quarantineMetaPath root objectId = quarantineDir root </> (UUID.toString objectId <> ".json")


attestationPath :: FilePath -> UUID -> FilePath
attestationPath root objectId = attestationsDir root </> (UUID.toString objectId <> ".owl")


maxObjectBytes :: Int
maxObjectBytes = 16 * 1024 * 1024


{- | 受け取ったオブジェクトを Quarantine に置いて検証・昇格する。
既に正本・Quarantine にあるものは重複として捨てる（FR-SYN-006）。
-}
receiveObject
    :: KeyStore -> FilePath -> UUID -> UUID -> UUID -> ByteString -> IO (Either StoreError Promotion)
receiveObject keys root peer from objectId bytes
    | BS.length bytes > maxObjectBytes =
        pure (Right (Promotion 0 0 1))
    | otherwise = do
        known <- syncInventory root
        if objectId `elem` known
            then do
                existing <- existingBytes root objectId
                same <- maybe (pure False) (sameSigned objectId bytes) existing
                if same
                    then pure (Right (Promotion 0 0 0))
                    else do
                        Id evidenceId <- generateId
                        storeQuarantined root from evidenceId bytes (Just EquivocationReason)
                        pure (Right (Promotion 0 0 1))
            else do
                storeQuarantined root from objectId bytes Nothing
                promoteQuarantine keys root peer
    where
        -- 値を消した写し（9.15.3）は、バイト列が違っても署名した body が同じ。重複として捨てる
        sameSigned objectId' new old
            | new == old = pure True
            | otherwise =
                loadIdentity root >>= \case
                    Right (Just book) -> do
                        opened <- for [new, old] (verifyObject keys peer book (Just objectId'))
                        pure case opened of
                            [Right a, Right b] ->
                                (verifiedKind a, verifiedBodyBytes a) == (verifiedKind b, verifiedBodyBytes b)
                            _ -> False
                    _ -> pure False
        existingBytes r oid = do
            promoted <- syncObjectBytes r oid
            case promoted of
                Just b -> pure (Just b)
                Nothing -> do
                    let
                        file = quarantinePath r oid
                    exists <- doesFileExist file
                    if exists then Just <$> readStrict file else pure Nothing


storeQuarantined :: FilePath -> UUID -> UUID -> ByteString -> Maybe QuarantineReason -> IO ()
storeQuarantined root from objectId bytes reason = do
    now <- getCurrentTime
    writeDurably root True (quarantinePath root objectId) (LBS.fromStrict bytes)
    writeMeta root (Quarantined objectId (Just from) reason (Just now))


writeMeta :: FilePath -> Quarantined -> IO ()
writeMeta root q =
    writeDurably root True (quarantineMetaPath root (quarantinedObject q))
        $ Aeson.encode
        $ object
            [ "object" .= quarantinedObject q
            , "from" .= quarantinedFrom q
            , "reason" .= fmap show (quarantinedReason q)
            , "at" .= quarantinedAt q
            ]


listQuarantine :: FilePath -> IO [Quarantined]
listQuarantine root = do
    exists <- doesDirectoryExist (quarantineDir root)
    if not exists
        then pure []
        else do
            files <- listDirectory (quarantineDir root)
            let
                ids =
                    sort
                        [ objectId
                        | file <- files
                        , takeExtension file == ".owl"
                        , Just objectId <- [UUID.fromString (dropExtension (takeFileName file))]
                        ]
            forM ids \objectId -> do
                meta <- readMeta root objectId
                pure (fromMaybe (Quarantined objectId Nothing Nothing Nothing) meta)


readMeta :: FilePath -> UUID -> IO (Maybe Quarantined)
readMeta root objectId = do
    exists <- doesFileExist (quarantineMetaPath root objectId)
    if not exists
        then pure Nothing
        else do
            bytes <- readStrict (quarantineMetaPath root objectId)
            pure case Aeson.eitherDecodeStrict bytes of
                Left _ -> Nothing
                Right value -> AesonTypes.parseMaybe parseMeta value
    where
        parseMeta = Aeson.withObject "quarantine" \o ->
            Quarantined
                <$> o .: "object"
                <*> o .: "from"
                <*> (fmap (>>= readReason) (o .: "reason"))
                <*> o .: "at"
        readReason text = lookup text [(show r, r) | r <- allReasons]
        allReasons =
            [ Malformed
            , UnsupportedVersion
            , ForeignRepository
            , Undecryptable
            , AwaitingKey
            , NonCanonical
            , InvalidSignature
            , RevokedPeer
            , Unauthorized
            , SchemaViolation
            , DagViolation
            , EquivocationReason
            , DomainViolation
            , DanglingReference
            , AwaitingParent
            , AwaitingMembership
            , AwaitingRedaction
            ]


-- | Quarantine の項目を捨てる。Equivocation の証拠は、明示的に強制しない限り残す（9.11.6）。
discardQuarantine :: FilePath -> UUID -> Bool -> IO Bool
discardQuarantine root objectId force = do
    items <- listQuarantine root
    case filter ((== objectId) . quarantinedObject) items of
        [] -> pure False
        q : _
            | quarantinedReason q == Just EquivocationReason && not force -> pure False
            | otherwise -> do
                removeIfExists (quarantinePath root objectId)
                removeIfExists (quarantineMetaPath root objectId)
                pure True
    where
        removeIfExists file = do
            exists <- doesFileExist file
            when exists (removeFile file)


-- | Anti-Entropy の照合対象：正本・Attestation・Quarantine のオブジェクト ID（9.11.3）。
syncInventory :: FilePath -> IO [UUID]
syncInventory root = do
    objects <- objectFiles root
    -- ばらのファイルを先に見る（まとめる処理は、Pack を書いてからばらのファイルを消す）
    packed <- packedIds root
    attestations <- dirIds (attestationsDir root)
    quarantined <- map quarantinedObject <$> listQuarantine root
    pure
        ( sort
            (Set.toList (Set.fromList ([i | (Just i, _) <- objects] <> packed <> attestations <> quarantined)))
        )
    where
        dirIds dir = do
            exists <- doesDirectoryExist dir
            if not exists
                then pure []
                else do
                    files <- listDirectory dir
                    pure
                        [ objectId
                        | file <- files
                        , takeExtension file == ".owl"
                        , Just objectId <- [UUID.fromString (dropExtension (takeFileName file))]
                        ]


-- | 転送のために暗号化オブジェクトのバイト列を読む（中身は解釈しない）。
syncObjectBytes :: FilePath -> UUID -> IO (Maybe ByteString)
syncObjectBytes root objectId = do
    let
        candidates = [objectPath root objectId, attestationPath root objectId]
    -- 読む間に Pack にまとめられてばらのファイルが消えたら、Pack から読む
    loose <- traverse (try @IOException . readStrict) candidates
    case rights loose of
        bytes : _ -> pure (Just bytes)
        [] -> packedBytes root objectId


ownManifestBytes :: KeyStore -> FilePath -> UUID -> IO (Maybe (Word64, ByteString))
ownManifestBytes keys root peer = do
    loaded <- loadBook keys root peer
    case loaded of
        Right stored
            | Just _book <- storedBookId stored
            , Just (manifest, _) <- storedManifest stored
            , -- 読込が Manifest を読んだバイト列（読み直すと、その間の追記で seq と中身が食い違う）
              Just bytes <- storedManifestBytes stored ->
                pure (Just (manifestSeq manifest, bytes))
            | otherwise -> pure Nothing
        Left _ -> pure Nothing


{- | 他の端末の Manifest を受け取る。署名・Membership・巻き戻し（9.4.3）を確かめてから保存し、
受け入れた seq を記録する。同じ seq で内容が違うものは Equivocation として拒否する。
-}
receiveManifest
    :: KeyStore -> FilePath -> UUID -> UUID -> ByteString -> IO (Either StoreError Bool)
receiveManifest keys root peer from bytes = guarded $ withLock root peer do
    loaded <- loadBook keys root peer
    case loaded of
        Left e -> pure (Left e)
        Right stored -> case storedBookId stored of
            Nothing -> pure (Right False)
            Just book -> do
                -- 確かめ終えるまで、前に受け入れた Manifest を置き換えない
                previous <- heldManifestBytes root from
                checked <- readManifestBytes keys root book peer from bytes
                let
                    seen = storedSeen stored
                    known = Map.findWithDefault 0 from seen
                case checked of
                    Right (manifest, _)
                        | memberValid stored from (manifestEpoch manifest)
                        , manifestSeq manifest > known
                            || manifestSeq manifest == known && all (== bytes) previous -> do
                            writeDurably root True (manifestPath root from) (LBS.fromStrict bytes)
                            saveSeen root (Map.insert from (manifestSeq manifest) seen)
                            pure (Right True)
                    _ -> pure (Right False)


-- | 前に受け入れた、他の端末の Manifest のバイト列。
heldManifestBytes :: FilePath -> UUID -> IO (Maybe ByteString)
heldManifestBytes root from = do
    held <- doesFileExist (manifestPath root from)
    if held then Just <$> readStrict (manifestPath root from) else pure Nothing


{- | Manifest を求めた端末（@requester@）への答え（9.4.3）：自端末の Manifest と、前に受け入れた相手の Manifest。
後者は、相手が帳簿のフォルダも資格情報ストアも巻き戻していたときに、相手が自分で気づくための証拠になる。
相手自身の署名を相手が確かめるので、送る側を信じる必要はない。どちらも Envelope のまま（hushway は中身を読めない）。

形式：自端末の Manifest の長さ（4 バイト、ビッグエンディアン）‖ 自端末の Manifest ‖ 相手の Manifest（なければ空）。
-}
manifestReply :: KeyStore -> FilePath -> UUID -> UUID -> IO (Maybe (Word64, ByteString))
manifestReply keys root peer requester =
    ownManifestBytes keys root peer >>= traverse \(number, own) -> do
        held <- if requester == peer then pure Nothing else heldManifestBytes root requester
        let
            size = LBS.toStrict (Builder.toLazyByteString (Builder.word32BE (fromIntegral (BS.length own))))
        pure (number, size <> own <> fold held)


{- | 'manifestReply' を受け取る：相手の Manifest は 'receiveManifest' で、自端末の Manifest は巻き戻しの証拠として確かめる。
相手の Manifest を受け入れたかを返す。長さが合わなければ何もしない。
-}
receiveManifestReply
    :: KeyStore -> FilePath -> UUID -> UUID -> ByteString -> IO (Either StoreError Bool)
receiveManifestReply keys root peer from reply
    | BS.length sizeBytes == 4 && BS.length rest >= size = runExceptT do
        unless (BS.null witness) (ExceptT (recallManifest keys root peer witness))
        ExceptT (receiveManifest keys root peer from theirs)
    | otherwise = pure (Right False)
    where
        (sizeBytes, rest) = BS.splitAt 4 reply
        size = BS.foldl' (\n b -> n * 256 + fromIntegral b) 0 sizeBytes
        (theirs, witness) = BS.splitAt size rest


{- | 他の端末が持っていた自端末の Manifest（@witness@）が、いまの正本の Manifest より新しいか、同じ番号で内容が違えば、
控えと番号の記録をそれに合わせる。次に開いたときに巻き戻しとして知らせ、次の番号はそれより大きくなる。
正本は変えない（失われた記録は、同期か復元で戻す）。自端末の署名がなければ使わない。
-}
recallManifest :: KeyStore -> FilePath -> UUID -> ByteString -> IO (Either StoreError ())
recallManifest keys root peer witness = guarded $ withLock root peer $ runExceptT do
    stored <- ExceptT (loadBook keys root peer)
    for_ (storedBookId stored) \book ->
        liftIO (readManifestBytes keys root book peer peer witness) >>= \case
            Right (recalled, hash)
                | manifestSeq recalled >= Map.findWithDefault 0 peer (storedSeen stored)
                , Just hash /= (snd <$> storedManifest stored) -> liftIO do
                    -- 番号の記録も変えるので、開いたままの帳簿からの追記も読み直して、この番号より大きい番号を使う
                    saveSeen root (Map.insert peer (manifestSeq recalled) (storedSeen stored))
                    void (saveCheckpoint keys book peer (Checkpoint (manifestSeq recalled) hash))
            _ -> pure ()


memberValid :: StoredBook -> UUID -> Epoch -> Bool
memberValid stored peer epoch =
    membershipOrganization (bookMembership (storedState stored)) == Nothing
        || isJust (validAt (Id peer) epoch (bookMembership (storedState stored)))


-- * 昇格


data Candidate = Candidate {
    candidateObject :: UUID
    , candidateBytes :: ByteString
    , candidateKind :: CandidateKind
    }


data CandidateKind
    = CandidateTx StoredTx
    | CandidateKeyEnvelope KeyEnvelope
    | CandidateAttestation
    | CandidateDuplicate
    deriving stock (Eq, Show)


{- | 失効・停止の境界（6.22.2・6.25.6 の AU4、DEC-043）。正本の Tx（@canonical@）と今回昇格しようとする Tx（@candidates@）から、
候補のうち受け入れられない Tx の ID を返す。

失効した端末・停止した利用者・停止したパスキーに頼る Tx で、失効・停止を記録した Tx の Epoch 以下の Epoch を名乗るものは、
その記録の Tx の祖先にあるか、別の失効していない端末の Tx の祖先にあるときだけ受け入れる。Epoch は書いた端末が選べる値で、
それだけでは失効・停止の後に作られた Tx と見分けられないため。書いた端末自身の後の Tx は裏書きに数えない。
-}
beyondRevocation :: [TxBody] -> [TxBody] -> Set (Id 'KTx)
beyondRevocation canonical candidates =
    Set.fromList
        [ txId (bodyHeader tx)
        | tx <- candidates
        , revocation <- concatMap (\subject -> Map.findWithDefault [] subject revocations) (subjectsOf tx)
        , txId (bodyHeader tx) /= txId (bodyHeader revocation)
        , bodyEpoch tx <= bodyEpoch revocation
        , not (txId (bodyHeader tx) `Set.member` ancestorsOf [revocation])
        , not (vouchedFor tx)
        ]
    where
        everything = canonical <> candidates
        byId = Map.fromList [(txId (bodyHeader tx), tx) | tx <- everything]
        -- 失効・停止されたものごとの、それを記録した Tx
        revocations =
            Map.fromListWith
                (<>)
                [ (subject, [tx])
                | tx <- everything
                , subject <- concatMap revokedBy (bodyEvents tx)
                ]
        revokedBy = \case
            MembershipEvent (PeerRevoked (Id revoked) _) -> [RevokedPeerOf revoked]
            -- 復旧は、新しい Owner 以外のすべての端末を失効させる（復旧を書いた既存の端末も含む。6.22.2）
            MembershipEvent (OwnerRecovered (Id owner) _ _ _) ->
                [RevokedPeerOf author | author <- Set.toList authors, author /= owner]
            ActorEvent (ActorRegistry.ActorRetired actor _) -> [RetiredActorOf actor]
            ActorEvent (ActorRegistry.CredentialRevoked _ credential _) -> [RevokedCredentialOf credential]
            ActorEvent (ActorRegistry.ActorCredentialsReset _ credentials) -> map RevokedCredentialOf credentials
            _ -> []
        authors = Set.fromList (map bodyPeer everything)
        -- Tx が頼る端末・利用者・パスキー。名乗り（'Declared'）は本人確認を持たないので対象外
        subjectsOf tx =
            RevokedPeerOf (bodyPeer tx) : case txActor (bodyHeader tx) of
                User (Registered actor) -> [RetiredActorOf actor]
                User (SignedIn actor session) ->
                    RetiredActorOf actor
                        : [RevokedCredentialOf credential | Just credential <- [Map.lookup session sessionCredentials]]
                User (Approved actor evidence) ->
                    [RetiredActorOf actor, RevokedCredentialOf (ActorRegistry.evidenceCredential evidence)]
                _ -> []
        sessionCredentials =
            Map.fromList
                [ ( ActorRegistry.termsSession (ActorRegistry.sessionTerms start)
                  , ActorRegistry.evidenceCredential (ActorRegistry.sessionEvidence start)
                  )
                | tx <- everything
                , ActorEvent (ActorRegistry.ActorSignedIn start) <- bodyEvents tx
                ]
        -- 失効していない端末ごとの、その端末の Tx が基にしている Tx（裏書き）
        vouchedBy =
            Map.map
                ancestorsOf
                ( Map.fromListWith
                    (<>)
                    [(bodyPeer tx, [tx]) | tx <- everything, not (Map.member (RevokedPeerOf (bodyPeer tx)) revocations)]
                )
        vouchedFor tx =
            or
                [ txId (bodyHeader tx) `Set.member` seen
                | (voucher, seen) <- Map.toList vouchedBy
                , voucher /= bodyPeer tx
                ]
        -- 親をたどって到達できる Tx（自分自身は含めない）
        ancestorsOf starts = go Set.empty (concatMap parentsOf starts)
            where
                go seen [] = seen
                go seen (next : rest)
                    | next `Set.member` seen = go seen rest
                    | otherwise = go (Set.insert next seen) (maybe [] parentsOf (Map.lookup next byId) <> rest)
        parentsOf = Map.keys . bodyParents


-- | 失効・停止の対象（'beyondRevocation'）。
data Revoked
    = RevokedPeerOf UUID
    | RetiredActorOf ActorRegistry.ActorId
    | RevokedCredentialOf ActorRegistry.CredentialId
    deriving stock (Eq, Ord)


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
                            (map stxBody (Map.elems (storedTxs stored)))
                            [stxBody tx | (_, Candidate _ _ (CandidateTx tx)) <- accepted]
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


classify
    :: KeyStore
    -> FilePath
    -> UUID
    -> BookId
    -> StoredBook
    -> Quarantined
    -> IO (Either QuarantineReason Candidate)
classify keys root peer book stored q = do
    bytes <- readStrict (quarantinePath root (quarantinedObject q))
    case Aeson.eitherDecodeStrict bytes of
        Right value
            | Right envelope <- decodeKeyEnvelope value ->
                pure (classifyKeyEnvelope stored book q bytes envelope)
        _ -> classifyEnvelope keys peer book stored q bytes


classifyKeyEnvelope
    :: StoredBook
    -> BookId
    -> Quarantined
    -> ByteString
    -> KeyEnvelope
    -> Either QuarantineReason Candidate
classifyKeyEnvelope stored (Id repository) q bytes envelope
    | envelopeRepository envelope /= repository = Left ForeignRepository
    | Just org <- membershipOrganization membership
    , envelopeOrganization envelope /= org =
        Left ForeignRepository
    | otherwise = case validAt (envelopeWrapper envelope) (envelopeEpoch envelope) membership of
        Nothing
            | envelopeEpoch envelope > membershipEpoch membership -> Left AwaitingMembership
            | otherwise -> Left RevokedPeer
        Just member
            | verifyKeyEnvelope member envelope ->
                Right (Candidate (quarantinedObject q) bytes (CandidateKeyEnvelope envelope))
            | otherwise -> Left InvalidSignature
    where
        membership = bookMembership (storedState stored)


verifyKeyEnvelope :: Member -> KeyEnvelope -> Bool
verifyKeyEnvelope member envelope = case Ed.publicKey (memberSigningKeyBytes (memberSigningKey member)) of
    CryptoPassed public -> verifyBody public "KeyEnvelope" (envelopeBody envelope) (envelopeSignature envelope) == Right ()
    CryptoFailed _ -> False


classifyEnvelope
    :: KeyStore
    -> UUID
    -> BookId
    -> StoredBook
    -> Quarantined
    -> ByteString
    -> IO (Either QuarantineReason Candidate)
classifyEnvelope keys peer book stored q bytes = do
    decoded <- verifyObject keys peer book (Just (quarantinedObject q)) bytes
    pure case decoded of
        Left reason -> Left (reasonOf reason)
        Right v -> case verifiedKind v of
            "Tx" -> classifyTx book stored q bytes v
            "Attestation" -> classifyAttestation stored q bytes (verifiedBody v)
            _ -> Left SchemaViolation
    where
        reasonOf reason
            | isUnsupported reason = UnsupportedVersion
            | "帳簿またはオブジェクト" `T.isInfixOf` T.pack reason = ForeignRepository
            | "署名" `T.isInfixOf` T.pack reason = InvalidSignature
            | "鍵がこの端末に登録されていない" `T.isInfixOf` T.pack reason = AwaitingKey
            | "非正規" `T.isInfixOf` T.pack reason = NonCanonical
            | otherwise = Malformed


-- | 署名は正しいが形式に合わない body の理由。新しい OWL が書いたものは、更新すれば読める。
schemaReason :: String -> QuarantineReason
schemaReason reason
    | isUnsupported reason = UnsupportedVersion
    | otherwise = SchemaViolation


classifyTx
    :: BookId
    -> StoredBook
    -> Quarantined
    -> ByteString
    -> VerifiedObject
    -> Either QuarantineReason Candidate
classifyTx book stored q bytes v = case decodeTxBody (verifiedBody v) of
    Left reason -> Left (schemaReason reason)
    Right tx
        | txBook (bodyHeader tx) /= book -> Left ForeignRepository
        | not (isCanonicalTx v tx) -> Left NonCanonical
    Right _ -> case attestedTx book (Just (quarantinedObject q)) v of
        Left _ -> Left SchemaViolation
        Right received -> classifyReceived received
    where
        classifyReceived received
            | Just existing <- Map.lookup (txId header) (storedTxs stored)
            , stxDigest existing /= stxDigest received =
                Left EquivocationReason
            | isJust (Map.lookup (txId header) (storedTxs stored)) =
                Right (Candidate (quarantinedObject q) bytes CandidateDuplicate)
            | otherwise = case membershipCheck stored (stxBody received) of
                Just reason -> Left reason
                Nothing -> Right (Candidate (quarantinedObject q) bytes (CandidateTx received))
            where
                header = bodyHeader (stxBody received)


classifyAttestation
    :: StoredBook -> Quarantined -> ByteString -> Value -> Either QuarantineReason Candidate
classifyAttestation stored q bytes body =
    case decodeMergeAttestation body of
        Left reason -> Left (schemaReason reason)
        Right a
            | Just (attestedBook a) /= storedBookId stored -> Left ForeignRepository
            | attestingPeer a == UUID.nil -> Left InvalidSignature
            | Just reason <- memberCheck stored (attestingPeer a) (attestingEpoch a) -> Left reason
            | contradicts a -> Left SchemaViolation
            | otherwise -> Right (Candidate (quarantinedObject q) bytes CandidateAttestation)
    where
        -- 統合 Tx がまだ届いていなければ、照合は読むとき（'attestationFor'）に行う
        contradicts a =
            maybe False ((/= attestedDigest a) . stxDigest) (Map.lookup (attestedMerge a) (storedTxs stored))


memberCheck :: StoredBook -> UUID -> Epoch -> Maybe QuarantineReason
memberCheck stored author epoch
    | membershipOrganization membership == Nothing = Nothing
    | epoch > membershipEpoch membership = Just AwaitingMembership
    | isJust (validAt (Id author) epoch membership) = Nothing
    | otherwise = Just RevokedPeer
    where
        membership = bookMembership (storedState stored)


membershipCheck :: StoredBook -> TxBody -> Maybe QuarantineReason
membershipCheck stored tx = case txLink (bodyHeader tx) of
    Merges _ _ -> Nothing
    _ -> case memberCheck stored (bodyPeer tx) (bodyEpoch tx) of
        Just reason -> Just reason
        Nothing
            | membershipOrganization membership /= Nothing
            , not (hasPermissionAt (Id (bodyPeer tx)) required (bodyEpoch tx) membership) ->
                Just Unauthorized
            | otherwise -> Nothing
    where
        membership = bookMembership (storedState stored)
        required
            | isMembershipOnly tx = ManageMembership
            | otherwise = WriteAccounting
        isMembershipOnly t =
            not (null (bodyEvents t))
                && all (\case MembershipEvent _ -> True; _ -> False) (bodyEvents t)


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
    (results, waiting) <- judge candidates
    let
        accepted = [c | (c, Right _) <- results]
        toWrite = [c | (c, Right True) <- results]
        rejected = [(c, r) | (c, Left r) <- results, r /= AwaitingParent]
        stillWaiting = waiting <> [(c, AwaitingParent) | (c, Left AwaitingParent) <- results]
    unless (null toWrite) (writePromoted keys root peer book stored toWrite)
    for_ accepted \c -> do
        removeFile (quarantinePath root (candidateObject c))
        exists <- doesFileExist (quarantineMetaPath root (candidateObject c))
        when exists (removeFile (quarantineMetaPath root (candidateObject c)))
    pure (length [c | c <- toWrite, notDuplicate c], stillWaiting, rejected)
    where
        -- done は逆順に積む（判定は先行候補の集合だけを見るので順序は効かない）
        step done candidate = (: done) <$> tryPromote stored done candidate
        -- 値の欠けた Tx は、その抹消の宣言も一緒に受け入れられるときだけ受け入れる（9.15.3）。宣言は子孫にあるので、
        -- 候補をまとめて判定し、宣言のないものを外してから判定し直す
        judge remaining = do
            let
                (ordered, orphans) = orderCandidates (Map.keysSet (storedTxs stored)) remaining
            -- 先に判定した候補の結果が後の候補（子・重複）の判定に効くので、順に判定する
            results <- foldM step [] ordered
            let
                declared =
                    declaredValues
                        (Map.elems (storedTxs stored) <> [tx | (Candidate _ _ (CandidateTx tx), Right True) <- results])
                undeclared =
                    [ c
                    | (c@(Candidate _ _ (CandidateTx tx)), Right True) <- results
                    , not
                        ( stxErased tx
                            `Set.isSubsetOf` Map.findWithDefault Set.empty (txId (bodyHeader (stxBody tx))) declared
                        )
                    ]
                dropped = Set.fromList (map candidateObject undeclared)
            if null undeclared
                then pure (results, [(c, AwaitingParent) | c <- orphans])
                else do
                    (again, others) <- judge (filter ((`Set.notMember` dropped) . candidateObject) remaining)
                    pure (again, [(c, AwaitingRedaction) | c <- undeclared] <> others)
        notDuplicate c = case candidateKind c of CandidateDuplicate -> False; _ -> True


orderCandidates :: Set (Id 'KTx) -> [Candidate] -> ([Candidate], [Candidate])
orderCandidates known candidates = go known [] candidates
    where
        go _ done [] = (reverse done, [])
        go available done remaining =
            case filter (ready available) remaining of
                [] -> (reverse done, remaining)
                next : _ ->
                    go
                        (available <> candidateTxIds next)
                        (next : done)
                        (filter ((/= candidateObject next) . candidateObject) remaining)
        ready available c = case candidateKind c of
            CandidateTx tx -> all (`Set.member` available) (Map.keys (bodyParents (stxBody tx)))
            _ -> True
        candidateTxIds c = case candidateKind c of
            CandidateTx tx -> Set.singleton (txId (bodyHeader (stxBody tx)))
            _ -> Set.empty


{- | 候補一つの判定。'Right' 'True' は正本に書くもの、'Right' 'False' は重複として捨てるもの。
親の 'TxDigest' が正本・先行候補と合わなければ 'DagViolation'（9.11.6）。
親の候補が昇格しなかった子は、親が届くまで 'AwaitingParent' で待つ。
-}
tryPromote
    :: StoredBook
    -> [(Candidate, Either QuarantineReason Bool)]
    -> Candidate
    -> IO (Candidate, Either QuarantineReason Bool)
tryPromote stored prior candidate = pure (candidate, verdict)
    where
        verdict = case candidateKind candidate of
            CandidateTx tx
                | Just existing <- Map.lookup txId' knownDigests
                , existing /= stxDigest tx ->
                    Left EquivocationReason
                | Map.member txId' knownDigests ->
                    Right False
                | any parentRejected (Map.keys (bodyParents (stxBody tx))) ->
                    Left AwaitingParent
                | any parentDigestMismatch (Map.toList (bodyParents (stxBody tx))) ->
                    Left DagViolation
                | otherwise -> True <$ domainCheck stored acceptedPrior candidate
                where
                    txId' = txId (bodyHeader (stxBody tx))
            _ -> Right True
        knownDigests =
            Map.map stxDigest (storedTxs stored)
                <> Map.fromList
                    [ (txId (bodyHeader (stxBody tx)), stxDigest tx)
                    | (c, Right _) <- prior
                    , CandidateTx tx <- [candidateKind c]
                    ]
        acceptedPrior = [c | (c, Right _) <- prior]
        rejectedTxIds =
            Set.fromList
                [ txId (bodyHeader (stxBody tx))
                | (c, Left _) <- prior
                , CandidateTx tx <- [candidateKind c]
                ]
        parentRejected parent =
            parent `Set.member` rejectedTxIds && parent `Map.notMember` knownDigests
        parentDigestMismatch (parent, claimed) =
            maybe False (/= claimed) (Map.lookup parent knownDigests)


domainCheck :: StoredBook -> [Candidate] -> Candidate -> Either QuarantineReason ()
domainCheck stored prior candidate
    | not mergeValid = Left DagViolation
    | Just reason <- actorCheck = Left reason
    | otherwise =
        case linearize (map fst history) of
            Left _ -> Left DagViolation
            Right lineage -> case replayHistory (orderedHistory lineage) of
                Right _ -> Right ()
                Left _
                    | isDiverged lineage -> Right ()
                    | otherwise -> Left DomainViolation
    where
        mergeValid = case candidateKind candidate of
            CandidateTx tx
                | Merges parents _ <- txLink (bodyHeader (stxBody tx)) ->
                    bodyPeer (stxBody tx) == UUID.nil
                        && bodyEpoch (stxBody tx) == Epoch 1
                        && null (bodyEvents (stxBody tx))
                        && case mergeBranchesWithDigests (head' parents) digests (reachableFrom (toList parents)) of
                            Right merged -> mergedTx merged == bodyHeader (stxBody tx)
                            Left _ -> False
            _ -> True
        head' (x :| _) = x
        -- 統合は親の集合だけで決まる（9.3.3）。受け取った端末にだけある系列を混ぜて再計算しない
        reachableFrom parents = filter ((`Set.member` ancestorIds) . txId . fst) history
            where
                ancestorIds = closure parents
        digests =
            Map.map stxDigest (storedTxs stored)
                <> Map.fromList
                    [ (txId (bodyHeader (stxBody tx)), stxDigest tx)
                    | c <- prior
                    , CandidateTx tx <- [candidateKind c]
                    ]
        upto = prior <> [candidate]
        history =
            storedHistory stored
                <> [ (bodyHeader (stxBody tx), bodyEvents (stxBody tx))
                   | c <- upto
                   , CandidateTx tx <- [candidateKind c]
                   ]
        orderedHistory lineage =
            [ (h, Map.findWithDefault [] (txId h) eventsOf)
            | h <- lineageOrder lineage
            ]
            where
                eventsOf = Map.fromList [(txId h, es) | (h, es) <- history]
        -- 本人確認の段（9.11.6）：祖先（親からたどれる Tx）だけを再生した
        -- 登録簿で、主体・承認・所有の証明・権限を確かめる。
        -- 分岐のドメイン誤りの許容で、承認の不正を通さない。
        actorCheck = case candidateKind candidate of
            CandidateTx tx -> case linearize (map fst history) of
                Left _ -> Just DagViolation
                Right lineage ->
                    let
                        ancestorIds = closure (Map.keys (bodyParents (stxBody tx)))
                        ancestorHistory =
                            [ (h, es)
                            | (h, es) <- orderedHistory lineage
                            , txId h `Set.member` ancestorIds
                            ]
                    in
                        case replayHistory ancestorHistory of
                            Left _ -> Just DomainViolation
                            Right ancestor ->
                                case validateActorTx ancestor (challengeValue tx) (stxBody tx) of
                                    Right () -> Nothing
                                    Left InvalidApproval -> Just ApprovalInvalid
                                    Left InvalidSession -> Just SessionInvalid
                                    Left InvalidCredentialProof -> Just CredentialProofInvalid
                                    Left MissingApproval -> Just ApprovalRequired
                                    Left (ActorRejected _) -> Just Unauthorized
            _ -> Nothing
        -- 指定した Tx と、その親からたどれるすべての Tx
        closure = go Set.empty
            where
                go seen [] = seen
                go seen (t : rest)
                    | t `Set.member` seen = go seen rest
                    | otherwise =
                        go
                            (Set.insert t seen)
                            (maybe [] (txParents . txLink . fst) (Map.lookup t byId) <> rest)
                byId = Map.fromList [(txId h, (h, es)) | (h, es) <- history]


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


-- * 統合・競合・解決


{- | 分岐していれば統合を試みる。競合があれば理由を返し、分岐のままにする。

記録を一つ受け取るたびには行わない。端末ごとに違う途中の組み合わせを統合すると、別々の統合 Tx ができ、
それをまた互いに統合し合う。すべての末端がそろってから行えば、どの端末でも同じ一つの統合 Tx になる（9.3.3）。
-}
mergeIfPossible :: KeyStore -> FilePath -> UUID -> IO (Either StoreError (Maybe MergeError))
mergeIfPossible keys root peer = guarded $ withLock root peer (Right <$> mergeLocked keys root peer)


{- | 受信が落ち着いたとき（正本が @quiet@ 巡の間変わらない）に、自分の順番なら統合する（9.11.7）。
統合したか、競合で統合できないか、することがなければ 'True'。順番を待つ・保存できなかったなら 'False'（次の巡で試す）。

端末が一斉に統合すると、見えている末端が少しでも違えば別々の統合 Tx ができ、それをまた一斉に統合し合って終わらない。
順番をずらせば、先の端末の統合が届き、後の端末は統合せずに済む。先の端末がいなければ、次の端末が引き継ぐ。
-}
mergeInTurn :: KeyStore -> FilePath -> UUID -> Int -> IO Bool
mergeInTurn keys root peer quiet = do
    loaded <- loadBook keys root peer
    case loaded of
        Right stored
            -- 正本へ移す途中（オブジェクトを書いた後、Manifest の前）で止まっていた。相手はこの端末が持っていると見るので、
            -- 送り直されない。Quarantine に残っているものから続きを行う
            | not (null (reportUnreachable (storedReport stored))) ->
                promoteQuarantine keys root peer >>= \case
                    Right resumed | promotedCount resumed > 0 -> pure False
                    _ -> settle stored
            | otherwise -> settle stored
        Left _ -> pure False
    where
        settle stored
            | not (maybe False isDiverged (storedLineage stored)) = pure True
            | quiet >= quietRoundsFor (Id peer) (bookMembership (storedState stored)) =
                isRight <$> mergeIfPossible keys root peer
            | otherwise = pure False


-- | 統合するまで、正本が変わらずにいる巡の数。有効な構成員の Peer ID の順に、一台ごとに 3 巡ずつ長く待つ。
quietRoundsFor :: Id 'KPeer -> MembershipState -> Int
quietRoundsFor peer membership = 1 + 3 * length (takeWhile (/= peer) turns)
    where
        turns =
            sort
                [memberPeer m | m <- findAllMembers membership, isJust (currentMember (memberPeer m) membership)]


mergeLocked :: KeyStore -> FilePath -> UUID -> IO (Maybe MergeError)
mergeLocked keys root peer = do
    loaded <- loadBook keys root peer
    case loaded of
        Left _ -> pure Nothing
        Right stored
            | not (maybe False isDiverged (storedLineage stored)) -> pure Nothing
            | otherwise -> case storedTips stored of
                [] -> pure Nothing
                local : _ -> do
                    let
                        digests = Map.map stxDigest (storedTxs stored)
                    case mergeBranchesWithDigests local digests (storedHistory stored) of
                        Left reason -> pure (Just reason)
                        Right merged -> do
                            appendMerge keys root peer stored merged
                            pure Nothing


appendMerge :: KeyStore -> FilePath -> UUID -> StoredBook -> Merged -> IO ()
appendMerge keys root peer stored merged = do
    case storedBookId stored of
        Nothing -> pure ()
        Just book -> do
            let
                header = mergedTx merged
                digestOf t = stxDigest <$> Map.lookup t (storedTxs stored)
            case encodeTxBody digestOf UUID.nil (Epoch 1) header [] of
                Left _ -> pure ()
                Right body -> do
                    let
                        Id objectId = txId header
                    sealed <- encodeObject keys peer objectId book "Tx" (plainBody body)
                    case sealed of
                        Left _ -> pure ()
                        Right bytes -> do
                            writeDurably root False (objectPath root objectId) bytes
                            writeAttestation keys root peer book stored header (sha256 (LBS.toStrict (canonicalJson body)))
                            updateManifestAfterMerge keys root peer book stored header body


writeAttestation
    :: KeyStore -> FilePath -> UUID -> BookId -> StoredBook -> TxHeader -> TxDigest -> IO ()
writeAttestation keys root peer book stored header digest = do
    Id objectId <- generateId
    now <- getCurrentTime
    epoch <- signingEpoch keys root peer book (bookMembership (storedState stored))
    let
        body =
            encodeMergeAttestation
                MergeAttestation {
                    attestedBook = book
                    , attestingPeer = peer
                    , attestingEpoch = epoch
                    , attestedMerge = txId header
                    , attestedDigest = digest
                    , attestedAt = now
                    }
    sealed <- encodeObject keys peer objectId book "Attestation" (plainBody body)
    case sealed of
        Right bytes -> writeDurably root False (attestationPath root objectId) bytes
        Left _ -> pure ()


-- | 統合 Tx の、正本にある内容を確かめた端末（統合 Tx の ID で引く）。違う内容への記録は数えない。
attestationFor :: KeyStore -> FilePath -> UUID -> Id 'KTx -> IO [UUID]
attestationFor keys root peer mergeTx = do
    loaded <- loadBook keys root peer
    case loaded of
        Right stored
            | Just book <- storedBookId stored -> do
                ids <- syncInventory root
                bodies <- forM ids \objectId -> do
                    bytes <- syncObjectBytes root objectId
                    case bytes of
                        Nothing -> pure Nothing
                        Just raw -> do
                            decoded <- decodeObject keys peer book (Just objectId) raw
                            pure case decoded of
                                Right ("Attestation", body)
                                    | Right a <- decodeMergeAttestation body
                                    , attestedMerge a == mergeTx
                                    , all ((== attestedDigest a) . stxDigest) (Map.lookup mergeTx (storedTxs stored)) ->
                                        Just (attestingPeer a)
                                _ -> Nothing
                pure (mapMaybe id bodies)
        _ -> pure []


updateManifestAfterMerge
    :: KeyStore -> FilePath -> UUID -> BookId -> StoredBook -> TxHeader -> Value -> IO ()
updateManifestAfterMerge keys root peer book stored header body = do
    now <- getCurrentTime
    ids <- newIdSupply
    epoch <- signingEpoch keys root peer book (bookMembership (storedState stored))
    let
        digest = sha256 (LBS.toStrict (canonicalJson body))
        before = maybe 0 (manifestSeq . fst) (storedManifest stored)
        next = max before (Map.findWithDefault 0 peer (storedSeen stored)) + 1
        manifest =
            Manifest
                peer
                epoch
                next
                (snd <$> storedManifest stored)
                (Map.singleton (txId header) digest)
                (Map.size (storedTxs stored) + 1)
                now
    sealed <- sealManifest keys book (ids 0) manifest >>= either fail pure
    void (commitManifest keys root book (Map.insert peer next (storedSeen stored)) manifest sealed)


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
    ids <- liftIO newIdSupply
    let
        state = storedState stored
        epoch = membershipEpoch (bookMembership state)
        env =
            CommandEnv {
                envActor = actor
                , envRecordedAt = now
                , envBookZone = utc
                , envIds = mkIdSupply ids
                , envPeer = Id peer
                , envFounder = Nothing
                , envApproval = Nothing
                , envCredentialProofs = []
                , envProofAssertions = []
                , envProofDigest = sha256 ""
                , envDraft = False
                }
        contentOf header =
            liftEither . first (const (ResolveUnapproved DraftChanged)) $
                encodeTxBody (\t -> stxDigest <$> Map.lookup t (storedTxs stored)) peer epoch header []
    resolved <-
        liftEither (first ResolveRefused (resolveBranches env keep reason (storedHistory stored)))
    let
        header = mergedTx resolved
        required registry = policyAt epoch registry == ActorRegistry.ApprovalRequired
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
