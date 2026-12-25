-- | 同期の Quarantine・昇格・統合・競合解決（設計書 9.11、AC-085〜AC-088）。
module Infrastructure.Sync.StoreSpec (spec) where

import Control.Monad (forM, void)
import Data.Aeson (Value (..))
import Data.Bits (xor)
import Data.Foldable (for_, toList)
import Data.List (elemIndex, unsnoc)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Time.Calendar (fromGregorian)
import Data.Time.Clock (UTCTime (..))
import Data.Word (Word64)
import Numeric.Natural (Natural)
import System.Directory (createDirectoryIfMissing, doesFileExist)
import System.FilePath (takeDirectory, (</>))
import Test.Hspec
import Test.QuickCheck
    ( checkCoverage
    , chooseInt
    , counterexample
    , cover
    , elements
    , forAll
    , generate
    , ioProperty
    , isSuccess
    , maxSuccess
    , quickCheckWithResult
    , shuffle
    , stdArgs
    , suchThat
    , vectorOf
    , (.&&.)
    , (===)
    )

import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T
import Data.UUID.Types qualified as UUID

import Application.Command.Book.CreateBook (createBook)
import Application.Command.Chart.AddAccount (addAccount)
import Application.Command.Env (Committed (..))
import Application.Command.Fact.RecordFact (recordFact)
import Application.Port.Chart.AddAccount
import Application.Port.Fact.RecordFact
import Application.Port.Resolve.Input (FactContentRequest (..))
import Domain.Actor.Approval (ActorClaim (..))
import Domain.Actor.Registry
    ( ActorEvent (..)
    , PasskeyEvidence (..)
    , SessionStart (..)
    , SessionTerms (..)
    , mkCredentialId
    )
import Domain.Book hiding (createBook)
import Domain.Event (DomainEvent (..))
import Domain.Fact (InitialFactStatus (..))
import Domain.Membership (MembershipEvent (..), mkMemberExchangeKey, mkMemberSigningKey)
import Domain.Shared.Actor (Actor (..), declaredUser)
import Domain.Shared.Digest (TxDigest, sha256Text)
import Domain.Shared.Epoch (Epoch (..))
import Domain.Shared.Id (Id (..), Kind (KTx))
import Domain.Shared.Reason (mkReason)
import Infrastructure.Codec (TxBody (..), encodeTxBody)
import Infrastructure.IdGen (generateId)
import Infrastructure.Store.Manifest (Manifest (..), loadManifest, saveManifest)
import Infrastructure.Store.MergeAttestation (MergeAttestation (..), encodeMergeAttestation)
import Infrastructure.Store.Object (objectPath)
import Infrastructure.Store.StateCache (stateCachePath)
import Infrastructure.Store.Tx
    ( LoadReport (..)
    , StoredBook (..)
    , StoredTx (..)
    , loadBook
    , storedTips
    )
import Infrastructure.Sync.Store
import Support.AppFixtures (createRequest, purchaseContent)
import Support.Fixtures (assured, expectJust, lastOf, mkId)
import Support.History (History (..), closingHistory, commit, historyEnv, recording)
import Support.Store (otherPeer, registerTestKeys, sealObject, sealTx, testKeys, testPeer)
import Support.TempDir (copyDirectory, withTempDir)

import Infrastructure.Store.Tx qualified as Tx


type Saved = (TxHeader, [DomainEvent])


recordedTxs :: History -> [Saved]
recordedTxs = map (fmap toList) . historyTxs


recorded :: Committed r -> Saved
recorded c = (committedTx c, toList (committedEvents c))


append :: FilePath -> [Id 'KTx] -> Saved -> IO ()
append root tips (h, es) = do
    case txLink h of
        Genesis -> registerTestKeys (txBook h)
        _ -> pure ()
    Tx.appendTx testKeys root testPeer tips h es >>= either (fail . show) (const (pure ()))


saveAll :: FilePath -> [Saved] -> IO ()
saveAll root txs =
    for_ (zip ([] : map (pure . txId . fst) txs) txs) (uncurry (append root))


loaded :: FilePath -> IO StoredBook
loaded root = loadBook testKeys root testPeer >>= either (fail . show) pure


forkFact :: Word64 -> Text -> BookState -> IO (Committed RecordFactResponse)
forkFact seed description s =
    either
        (fail . show)
        pure
        ( recordFact
            (historyEnv seed)
            s
            (RecordFactRequest Nothing purchaseContent {fcDescription = description} AsConfirmed "手入力")
        )


forkAccount :: Word64 -> Text -> BookState -> IO (Committed AddAccountResponse)
forkAccount seed code s =
    either
        (fail . show)
        pure
        (addAccount (historyEnv seed) s (AddAccountRequest code "分岐で追加" "51" True False False False))


-- | 他の端末が作った Tx を保存オブジェクトとして直接置き、Manifest の末端に加える。
placeBranch :: FilePath -> Saved -> IO ()
placeBranch root (h, es) = do
    registerTestKeys (txBook h)
    stored <- loaded root
    let
        digestOf t = stxDigest <$> Map.lookup t (storedTxs stored)
    Id objectId <- generateId
    body <- either (fail . show) pure (encodeTxBody digestOf otherPeer (Epoch 1) h es)
    createDirectoryIfMissing True (takeDirectory (objectPath root objectId))
    (digest, bytes) <- sealTx testKeys otherPeer objectId (txBook h) body
    LBS.writeFile (objectPath root objectId) bytes
    case storedManifest stored of
        Just (m, _) -> do
            Id o <- generateId
            void $
                saveManifest
                    testKeys
                    root
                    (txBook h)
                    o
                    m {
                        manifestTips = Map.insert (txId h) digest (manifestTips m)
                        , manifestTxCount = manifestTxCount m + 1
                        }
        Nothing -> fail "no manifest"


divergedFacts :: FilePath -> IO (Id 'KTx, Id 'KTx)
divergedFacts root = do
    h <- closingHistory
    let
        txs = recordedTxs h
    saveAll root txs
    a <- forkFact 400 "端末Aの記録" (historyState h)
    tip <- lastOf "the saved Txs" txs
    append root [txId (fst tip)] (recorded a)
    b <- forkFact 401 "端末Bの記録" (historyState h)
    placeBranch root (recorded b)
    pure (txId (committedTx a), txId (committedTx b))


-- | P-18・P-19 用の小さい履歴：帳簿の作成と事実 4 件（親子が一列につながる）。
smallHistory :: IO History
smallHistory = recording \r -> do
    _ <- commit r "create book" \e s -> createBook e s createRequest
    for_ [1 :: Int .. 4] \n ->
        commit r ("record fact " <> show n) \e s ->
            recordFact
                e
                s
                ( RecordFactRequest
                    Nothing
                    purchaseContent {fcDescription = "事実" <> T.pack (show n)}
                    AsConfirmed
                    "手入力"
                )


-- | 正本の同一性：Tx の集合と digest・末端・再生した状態（オブジェクト ID は含めない）。
canonicalOf :: StoredBook -> (Map.Map (Id 'KTx) TxDigest, [Id 'KTx], BookState)
canonicalOf stored =
    ( Map.map stxDigest (storedTxs stored)
    , storedTips stored
    , storedState stored
    )


spec :: Spec
-- テストごとに一時ディレクトリと帳簿（鍵の名前に入る UUID）が分かれるので、並列に実行する（設計書 13.17）
spec = parallel $ around withTempDir do
    describe "P-18 FR-SYN-006 FR-SYN-004 受信の順序と重複によらない昇格" do
        it "promotes the same object set to the same canonical store in any order with duplicates" \root -> do
            h <- smallHistory
            let
                txs = recordedTxs h
            saveAll root txs
            source <- loaded root
            inventory <- syncInventory root
            length inventory `shouldBe` length txs
            let
                objectOfTx = Map.map stxObject (storedTxs source)
                -- 親より先に届いた Tx があるか（順序の乱れの確認）
                childBeforeParent order =
                    or
                        [ indexOf child < indexOf parentOid
                        | (header, _) <- txs
                        , parent <- txParents (txLink header)
                        , Just child <- [Map.lookup (txId header) objectOfTx]
                        , Just parentObject <- [Map.lookup parent objectOfTx]
                        , let
                            indexOf oid = fromMaybe maxBound (elemIndex oid order)
                            parentOid = parentObject
                        ]
                receiveAll recipient order duplicates = do
                    saveAll recipient (take 1 txs)
                    let
                        deliveries =
                            concatMap
                                (\(oid, dup) -> oid : [oid | dup])
                                (zip order duplicates)
                                -- 末尾でもう一度まとめて再送する（Anti-Entropy の再照合）
                                <> reverse order
                    promotions <- forM deliveries \objectId -> do
                        bytes <- syncObjectBytes root objectId >>= maybe (fail "no bytes") pure
                        receiveObject testKeys recipient testPeer otherPeer objectId bytes
                            >>= either (fail . show) pure
                    quarantine <- listQuarantine recipient
                    book <- loaded recipient
                    pure (sum (map promotedCount promotions), quarantine, canonicalOf book)
            -- 重複と「親より先に届く子」は生成の段階で必ず含め、各試行で検査する。
            -- 割合を統計で確かめる checkCoverage は最低 100 回走らせ、受信ごとに帳簿を読み直すこのテストを重くする（設計書 13.17）
            result <-
                quickCheckWithResult stdArgs {maxSuccess = 25} $
                    forAll (vectorOf (length inventory) (elements [False, True]) `suchThat` or) \duplicates ->
                        ioProperty do
                            orderA <- generate (shuffle inventory)
                            -- 乱れていなければ（親がすべて先なら）逆順で、子を必ず親より先に届ける
                            orderB <-
                                if childBeforeParent orderA
                                    then generate (shuffle inventory)
                                    else pure (reverse orderA)
                            Id nameA <- generateId
                            Id nameB <- generateId
                            (promotedA, quarantineA, canonicalA) <-
                                receiveAll (root </> ("a-" <> UUID.toString nameA)) orderA duplicates
                            (promotedB, quarantineB, canonicalB) <-
                                receiveAll (root </> ("b-" <> UUID.toString nameB)) orderB (reverse duplicates)
                            pure $
                                counterexample "親より先に届く子がない" (childBeforeParent orderA || childBeforeParent orderB)
                                    .&&. (canonicalA === canonicalOf source)
                                    .&&. (canonicalB === canonicalOf source)
                                    .&&. (quarantineA === [])
                                    .&&. (quarantineB === [])
                                    -- 重複・再送を何度受けても、昇格は新しい Tx の数だけ
                                    .&&. (promotedA === length txs - 1)
                                    .&&. (promotedB === length txs - 1)
            result `shouldSatisfy` isSuccess

    describe "FR-MEM-003 DEC-043 失効の境界（6.22.2）" do
        let
            revoked = UUID.fromWords64 0x0196000000007000 0x8000000000000a01
            owner = UUID.fromWords64 0x0196000000007000 0x8000000000000a02
            other = UUID.fromWords64 0x0196000000007000 0x8000000000000a03
            reason = assured (either (const Nothing) Just (mkReason "端末の紛失"))
            revoke = MembershipEvent (PeerRevoked (Id revoked) reason)
            -- 共通の祖先（帳簿の作成）
            genesis = revocationTx 1 owner 1 [] []
            -- 失効させた端末が知っていた、失効した端末の Tx
            known = revocationTx 2 revoked 1 [1] []
            revocation = revocationTx 4 owner 1 [2] [revoke]
            -- 失効を知らずに（あるいは知っていて）古い Epoch で書いた Tx
            afterwards = revocationTx 5 revoked 1 [2] []
            ids = Set.fromList . map (mkId @'KTx)
        it
            "refuses a revoked device's Tx that neither the revocation nor a valid device has seen, even if relayed"
            \_ ->
                beyondRevocation [genesis, known, revocation] [afterwards] `shouldBe` ids [5]
        it "accepts a revoked device's Tx that the revocation has as an ancestor" \_ ->
            beyondRevocation [genesis] [known, revocation] `shouldBe` Set.empty
        it
            "accepts a revoked device's Tx that the revocation has as an ancestor, even after the revoking device is revoked itself"
            \_ -> do
                let
                    -- 失効させた端末が Epoch 2 で失効を記録し、後に Epoch 1 の別の端末に失効させられた
                    laterRevocation = revocationTx 4 owner 2 [2] [revoke]
                    demotion = revocationTx 7 other 1 [1] [MembershipEvent (PeerRevoked (Id owner) reason)]
                beyondRevocation [genesis, demotion] [known, laterRevocation] `shouldBe` Set.empty
        it "accepts a revoked device's Tx that another valid device has built on" \_ ->
            beyondRevocation [genesis, known, revocation] [afterwards, revocationTx 6 other 1 [5] []]
                `shouldBe` Set.empty
        it "does not count a Tx by the revoked device itself as building on it" \_ ->
            beyondRevocation [genesis, known, revocation] [afterwards, revocationTx 6 revoked 1 [5] []]
                `shouldBe` ids [5, 6]
        it "applies when the revocation arrives in the same batch" \_ ->
            beyondRevocation [genesis, known] [revocation, afterwards] `shouldBe` ids [5]
        it "leaves Tx of devices that were not revoked alone" \_ ->
            beyondRevocation [genesis, known, revocation] [revocationTx 6 other 1 [1] []] `shouldBe` Set.empty
        it "leaves Tx from after a re-registration (a later Epoch) to the Epoch check" \_ ->
            beyondRevocation [genesis, known, revocation] [revocationTx 6 revoked 3 [4] []] `shouldBe` Set.empty
        it
            "judges a recovery as revoking every device but the new owner, the device that wrote it included"
            \_ -> do
                let
                    recoveredBy author =
                        revocationTx
                            4
                            author
                            1
                            [2]
                            [ MembershipEvent
                                ( OwnerRecovered
                                    (Id owner)
                                    (assured (mkMemberSigningKey (BS.replicate 32 1)))
                                    (assured (mkMemberExchangeKey (BS.replicate 32 2)))
                                    BS.empty
                                )
                            ]
                -- 新しい Owner 自身が書いた復旧：Owner の続きの Tx は失効の対象外
                beyondRevocation [genesis, known, recoveredBy owner] [afterwards, revocationTx 6 owner 1 [1] []]
                    `shouldBe` ids [5]
                -- 既存の端末が書いた復旧：その端末も失効する（6.22.2 の復旧）
                beyondRevocation [genesis, known, recoveredBy other] [afterwards, revocationTx 6 other 1 [1] []]
                    `shouldBe` ids [5, 6]
    describe "AU4 FR-ACT-002 FR-ACT-004 DEC-043 利用者・パスキーの停止の境界（6.25.6）" do
        let
            device = UUID.fromWords64 0x0196000000007000 0x8000000000000b01
            owner = UUID.fromWords64 0x0196000000007000 0x8000000000000b02
            witness = UUID.fromWords64 0x0196000000007000 0x8000000000000b03
            retired = mkId 700
            colleague = mkId 701
            stolen = assured (mkCredentialId "stolen-passkey")
            kept = assured (mkCredentialId "kept-passkey")
            reason = assured (either (const Nothing) Just (mkReason "退職"))
            evidence credential = PasskeyEvidence credential "" "" ""
            as claim tx = tx {bodyHeader = (bodyHeader tx) {txActor = User claim}}
            genesis = revocationTx 1 owner 1 [] []
            -- 停止を記録した端末が受け取っていた、停止された利用者の Tx
            known = as (Registered retired) (revocationTx 2 device 1 [1] [])
            retirement = revocationTx 4 owner 1 [2] [ActorEvent (ActorRetired retired reason)]
            -- 有効な端末が、停止を知りながら古い Epoch で書いた Tx
            backdated claim = as claim (revocationTx 5 device 1 [2] [])
            ids = Set.fromList . map (mkId @'KTx)
        it "refuses a retired actor's Tx at an Epoch before the retirement that no one else has seen" \_ ->
            beyondRevocation [genesis, known, retirement] [backdated (Registered retired)] `shouldBe` ids [5]
        it "refuses a Tx approved by a retired actor in the same way" \_ ->
            beyondRevocation [genesis, known, retirement] [backdated (Approved retired (evidence kept))]
                `shouldBe` ids [5]
        it "accepts a retired actor's Tx that the retirement has as an ancestor" \_ ->
            beyondRevocation [genesis] [known, retirement] `shouldBe` Set.empty
        it "accepts a retired actor's Tx that another valid device has built on" \_ ->
            beyondRevocation
                [genesis, known, retirement]
                [backdated (Registered retired), revocationTx 6 witness 1 [5] []]
                `shouldBe` Set.empty
        it "does not count a later Tx of the same device as building on it" \_ ->
            beyondRevocation
                [genesis, known, retirement]
                [backdated (Registered retired), revocationTx 6 device 1 [5] []]
                `shouldBe` ids [5]
        it "accepts the retirement itself even when the retired actor records it" \_ ->
            beyondRevocation [genesis, known] [as (Registered retired) retirement] `shouldBe` Set.empty
        it "refuses a Tx approved with a revoked passkey while its actor stays active" \_ -> do
            let
                revocation = revocationTx 4 owner 1 [2] [ActorEvent (CredentialRevoked colleague stolen reason)]
            beyondRevocation [genesis, known, revocation] [backdated (Approved colleague (evidence stolen))]
                `shouldBe` ids [5]
            beyondRevocation [genesis, known, revocation] [backdated (Approved colleague (evidence kept))]
                `shouldBe` Set.empty
        it "refuses a Tx of a session started with a revoked passkey" \_ -> do
            let
                session = mkId 800
                terms =
                    SessionTerms
                        session
                        colleague
                        (mkId 900)
                        (Id device)
                        (UTCTime (fromGregorian 2027 1 1) 0)
                        (UTCTime (fromGregorian 2027 1 1) 3600)
                        (Epoch 1)
                signedIn = revocationTx 3 device 1 [2] [ActorEvent (ActorSignedIn (SessionStart terms (evidence stolen)))]
                revocation = revocationTx 4 owner 1 [3] [ActorEvent (CredentialRevoked colleague stolen reason)]
                inSession = as (SignedIn colleague session) (revocationTx 5 device 1 [3] [])
            beyondRevocation [genesis, known, signedIn, revocation] [inSession] `shouldBe` ids [5]
        it "treats a reset of the passkeys as revoking each of them" \_ -> do
            let
                reset = revocationTx 4 owner 1 [2] [ActorEvent (ActorCredentialsReset colleague [stolen])]
            beyondRevocation [genesis, known, reset] [backdated (Approved colleague (evidence stolen))]
                `shouldBe` ids [5]
        it "leaves names that are only declared, other actors and later Epochs alone" \_ ->
            beyondRevocation
                [genesis, known, retirement]
                [ backdated (Declared "retired")
                , as (Registered colleague) (revocationTx 6 device 1 [2] [])
                , as (Registered retired) (revocationTx 7 device 2 [4] [])
                ]
                `shouldBe` Set.empty
    describe "P-19 FR-SYN-005 NFR-SEC-014 Quarantine の検証" do
        it "promotes exactly the valid objects and quarantines every one-point corruption" \root -> do
            h <- smallHistory
            let
                txs = take 3 (recordedTxs h)
            (base, (candidateHeader, candidateEvents)) <- expectJust "three recorded Txs" (unsnoc txs)
            let
                book = txBook candidateHeader
                -- 受信する側の帳簿：最後の Tx を足す前の写し（TxDigest は保存のたびに変わるので、作り直さずに写す）
                prepared = root </> "prepared"
                origin = root </> "origin"
            saveAll origin base
            copyDirectory origin prepared
            (previous, _) <- lastOf "the base Txs" base
            append origin [txId previous] (candidateHeader, candidateEvents)
            source <- loaded origin
            candidate <- expectJust "the candidate" (Map.lookup (txId candidateHeader) (storedTxs source))
            candidateBytes <- BS.readFile (objectPath origin (stxObject candidate))
            let
                digestOf t = stxDigest <$> Map.lookup t (storedTxs source)
                bodyFor peer epoch header events =
                    either (fail . show) pure (encodeTxBody digestOf peer epoch header events)
                sealAs signer oid kind body =
                    sealObject testKeys signer oid book kind body
                sealedTx oid body = (oid,) . LBS.toStrict <$> sealAs testPeer oid "Tx" body
                candidateDigest = stxDigest candidate
                attestationTo tx digest author epoch =
                    encodeMergeAttestation
                        MergeAttestation {
                            attestedBook = book
                            , attestingPeer = author
                            , attestingEpoch = epoch
                            , attestedMerge = tx
                            , attestedDigest = digest
                            , attestedAt = txRecordedAt candidateHeader
                            }
                attestationBody = attestationTo (txId candidateHeader) candidateDigest
                withField k v = \case
                    Object fields -> Object (KeyMap.insert k v fields)
                    other -> other
                -- カテゴリごとの期待：昇格するか、Quarantine の理由
                expected = \case
                    0 -> Nothing
                    1 -> Just Malformed
                    3 -> Just ForeignRepository
                    4 -> Just ForeignRepository
                    5 -> Just InvalidSignature
                    6 -> Just AwaitingMembership
                    7 -> Just AwaitingKey
                    8 -> Just AwaitingParent
                    9 -> Just DagViolation
                    10 -> Just NonCanonical
                    11 -> Just UnsupportedVersion
                    12 -> Just EquivocationReason
                    13 -> Nothing
                    14 -> Just InvalidSignature
                    15 -> Just InvalidSignature
                    16 -> Just UnsupportedVersion
                    17 -> Just SchemaViolation
                    18 -> Just UnsupportedVersion
                    19 -> Just UnsupportedVersion
                    20 -> Just SchemaViolation
                    _ -> Just Malformed
            result <-
                quickCheckWithResult stdArgs {maxSuccess = 20} $
                    checkCoverage $
                        forAll (elements ([0, 0, 0, 0, 13, 13, 13] <> [1 .. 20] :: [Int])) \category ->
                            forAll (chooseInt (0, 100000)) \n -> ioProperty do
                                Id name <- generateId
                                let
                                    recipient = root </> ("q-" <> UUID.toString name)
                                copyDirectory prepared recipient
                                canonicalBefore <- canonicalOf <$> loaded recipient
                                Id objectId <- generateId
                                validBody <- bodyFor testPeer (Epoch 1) candidateHeader candidateEvents
                                validBytes <- LBS.toStrict <$> sealAs testPeer objectId "Tx" validBody
                                (receiveId, bytes) <- case category of
                                    1 -> pure (objectId, BS.pack (map (fromIntegral . fromEnum) ("not an envelope " <> show n)))
                                    2 ->
                                        let
                                            (prefix, suffix) = BS.splitAt (n `mod` BS.length validBytes) validBytes
                                        in
                                            pure
                                                ( objectId
                                                , prefix
                                                    <> case BS.uncons suffix of
                                                        Just (byte, rest) -> BS.cons (byte `xor` 1) rest
                                                        Nothing -> suffix
                                                )
                                    3 -> do
                                        let
                                            foreignBook = Id (UUID.fromWords 9 9 9 (fromIntegral n + 1))
                                        registerTestKeys foreignBook
                                        sealed <-
                                            sealObject testKeys testPeer objectId foreignBook "Tx" validBody
                                        pure (objectId, LBS.toStrict sealed)
                                    4 -> do
                                        Id wrongId <- generateId
                                        pure (wrongId, validBytes)
                                    5 -> (objectId,) . LBS.toStrict <$> sealAs otherPeer objectId "Tx" validBody
                                    6 -> do
                                        body <- bodyFor testPeer (Epoch 99) candidateHeader candidateEvents
                                        (objectId,) . LBS.toStrict <$> sealAs testPeer objectId "Tx" body
                                    7 -> do
                                        body <-
                                            bodyFor
                                                (UUID.fromWords 7 7 7 (fromIntegral n + 1))
                                                (Epoch 1)
                                                candidateHeader
                                                candidateEvents
                                        (objectId,) . LBS.toStrict <$> sealAs testPeer objectId "Tx" body
                                    8 -> do
                                        let
                                            orphan =
                                                candidateHeader {
                                                    txId = mkId (9000 + n)
                                                    , txLink = Follows (mkId (8000 + n))
                                                    }
                                        body <-
                                            either
                                                (fail . show)
                                                pure
                                                ( encodeTxBody
                                                    (const (Just (sha256Text "親")))
                                                    testPeer
                                                    (Epoch 1)
                                                    orphan
                                                    candidateEvents
                                                )
                                        (objectId,) . LBS.toStrict <$> sealAs testPeer objectId "Tx" body
                                    9 -> do
                                        body <-
                                            either
                                                (fail . show)
                                                pure
                                                ( encodeTxBody
                                                    (\t -> Just (sha256Text (T.pack (show t) <> "改ざん")))
                                                    testPeer
                                                    (Epoch 1)
                                                    candidateHeader
                                                    candidateEvents
                                                )
                                        (objectId,) . LBS.toStrict <$> sealAs testPeer objectId "Tx" body
                                    -- 同じ日時の、正規形でない書き方
                                    10 -> do
                                        let
                                            respelled = case validBody of
                                                Object fields
                                                    | Just (String at) <- KeyMap.lookup "recordedAt" fields ->
                                                        String (T.dropEnd 1 at <> "+00:00")
                                                _ -> Null
                                        sealedTx objectId (withField "recordedAt" respelled validBody)
                                    11 -> sealedTx objectId (withField "format" (Number 99) validBody)
                                    12 -> do
                                        (existingHeader, _) <- lastOf "the base Txs" base
                                        body <- bodyFor testPeer (Epoch 1) existingHeader []
                                        (objectId,) . LBS.toStrict <$> sealAs testPeer objectId "Tx" body
                                    13 ->
                                        (objectId,) . LBS.toStrict
                                            <$> sealAs testPeer objectId "Attestation" (attestationBody testPeer (Epoch 1))
                                    14 ->
                                        (objectId,) . LBS.toStrict
                                            <$> sealAs otherPeer objectId "Attestation" (attestationBody testPeer (Epoch 1))
                                    15 ->
                                        (objectId,) . LBS.toStrict
                                            <$> sealAs testPeer objectId "Attestation" (attestationBody UUID.nil (Epoch 1))
                                    16 -> sealedTx objectId (withField "extra" (Number 1) validBody)
                                    17 -> sealedTx objectId (withField "actor" Null validBody)
                                    18 ->
                                        (objectId,) . LBS.toStrict
                                            <$> sealAs
                                                testPeer
                                                objectId
                                                "Attestation"
                                                (withField "extra" (Number 1) (attestationBody testPeer (Epoch 1)))
                                    19 ->
                                        (objectId,) . LBS.toStrict
                                            <$> sealAs
                                                testPeer
                                                objectId
                                                "Attestation"
                                                (withField "format" (Number 99) (attestationBody testPeer (Epoch 1)))
                                    -- 正本にある Tx と同じ ID で、違う内容を確かめたとする記録
                                    20 ->
                                        (objectId,) . LBS.toStrict
                                            <$> sealAs
                                                testPeer
                                                objectId
                                                "Attestation"
                                                (attestationTo (txId previous) candidateDigest testPeer (Epoch 1))
                                    _ -> pure (stxObject candidate, candidateBytes)
                                promotion <-
                                    receiveObject testKeys recipient testPeer otherPeer receiveId bytes
                                        >>= either (fail . show) pure
                                items <- listQuarantine recipient
                                canonicalAfter <- canonicalOf <$> loaded recipient
                                attestations <-
                                    if category == 13
                                        then attestationFor testKeys recipient testPeer (txId candidateHeader)
                                        else pure []
                                let
                                    accepted = expected category == Nothing
                                    reasonOk = case (category, map quarantinedReason items) of
                                        -- 任意の 1 ビット反転は、壊れた場所で理由の種類が変わる
                                        (2, [Just _]) -> True
                                        (_, reasons) -> reasons == maybe [] (pure . Just) (expected category)
                                    canonicalOk = case category of
                                        0 -> canonicalAfter == canonicalOf source
                                        13 -> canonicalAfter == canonicalBefore && testPeer `elem` attestations
                                        _ -> canonicalAfter == canonicalBefore
                                pure
                                    $ cover 10 accepted "valid object"
                                    $ cover 50 (not accepted) "corrupted object"
                                    $ cover 5 (category `elem` [6, 7, 8]) "waiting for parent, key or membership"
                                    $ (promotedCount promotion === if accepted then 1 else 0)
                                        .&&. (reasonOk === True)
                                        .&&. (canonicalOk === True)
            result `shouldSatisfy` isSuccess

    describe "AC-088 Anti-Entropy の欠落補完" do
        it "promotes missing objects received out of order and drops duplicates" \root ->
            withTempDir \other -> do
                h <- closingHistory
                let
                    txs = recordedTxs h
                saveAll root txs
                saveAll other (take 1 txs)
                inventory <- syncInventory root
                have <- syncInventory other
                let
                    missing = [i | i <- inventory, i `notElem` have]
                missing `shouldSatisfy` (not . null)
                for_ (reverse missing) \objectId -> do
                    bytes <- syncObjectBytes root objectId >>= maybe (fail "no bytes") pure
                    receiveObject testKeys other testPeer otherPeer objectId bytes
                        >>= either (fail . show) (const (pure ()))
                listQuarantine other `shouldReturn` []
                tipsOther <- storedTips <$> loaded other
                tipsRoot <- storedTips <$> loaded root
                tipsOther `shouldBe` tipsRoot
                -- 同じオブジェクトをもう一度受け取っても重複しない
                case missing of
                    objectId : _ -> do
                        bytes <- syncObjectBytes root objectId >>= maybe (fail "no bytes") pure
                        receiveObject testKeys other testPeer otherPeer objectId bytes
                            `shouldReturn` Right (Promotion 0 0 0)
                        listQuarantine other `shouldReturn` []
                    [] -> expectationFailure "no missing objects"

    describe "AC-087 Quarantine と検証" do
        it "keeps malformed data out of the canonical store until discarded" \root -> do
            h <- closingHistory
            saveAll root (recordedTxs h)
            countBefore <- Map.size . storedTxs <$> loaded root
            Id objectId <- generateId
            receiveObject testKeys root testPeer otherPeer objectId "not an envelope"
                >>= either (fail . show) (const (pure ()))
            items <- listQuarantine root
            map quarantinedObject items `shouldBe` [objectId]
            map quarantinedReason items `shouldSatisfy` all (/= Nothing)
            Map.size . storedTxs <$> loaded root `shouldReturn` countBefore
            discardQuarantine root objectId False `shouldReturn` True
            listQuarantine root `shouldReturn` []

        it "rejects an equivocating transaction and keeps the evidence unless forced" \root -> do
            h <- closingHistory
            let
                txs = recordedTxs h
            saveAll root txs
            stored <- loaded root
            (header, _) <- lastOf "the saved Txs" txs
            let
                digestOf t = stxDigest <$> Map.lookup t (storedTxs stored)
            Id objectId <- generateId
            -- 同じ Tx ID でイベントを取り除いた、署名の通る別内容
            body <- either (fail . show) pure (encodeTxBody digestOf otherPeer (Epoch 1) header [])
            bytes <- sealObject testKeys otherPeer objectId (txBook header) "Tx" body
            receiveObject testKeys root testPeer otherPeer objectId (LBS.toStrict bytes)
                >>= either (fail . show) (const (pure ()))
            items <- listQuarantine root
            map quarantinedReason items `shouldBe` [Just EquivocationReason]
            discardQuarantine root objectId False `shouldReturn` False
            discardQuarantine root objectId True `shouldReturn` True

        it "does not store oversized objects" \root -> do
            h <- closingHistory
            saveAll root (recordedTxs h)
            Id objectId <- generateId
            receiveObject testKeys root testPeer otherPeer objectId (BS.replicate (17 * 1024 * 1024) 0)
                `shouldReturn` Right (Promotion 0 0 1)
            listQuarantine root `shouldReturn` []

        it "9.5.3 finishes a promotion that stopped after the object and before the manifest" \root -> withTempDir \source -> do
            h <- closingHistory
            let
                txs = recordedTxs h
            tip <- lastOf "the saved Txs" txs
            saveAll root txs
            copyDirectory root source
            mine <- forkFact 402 "端末Aの記録" (historyState h)
            theirs <- forkFact 403 "端末Bの記録" (historyState h)
            append root [txId (fst tip)] (recorded mine)
            append source [txId (fst tip)] (recorded theirs)
            branch <-
                Map.lookup (txId (committedTx theirs)) . storedTxs <$> loaded source >>= expectJust "their Tx"
            bytes <- syncObjectBytes source (stxObject branch) >>= expectJust "their object"
            withTempDir \stopped -> do
                copyDirectory root stopped
                _ <- receiveObject testKeys root testPeer otherPeer (stxObject branch) bytes
                whole <- loaded root
                Map.member (txId (committedTx theirs)) (storedTxs whole) `shouldBe` True
                -- 正本へ書いた後、Manifest の前に止まった：オブジェクトも Quarantine も残っている
                for_
                    [ objectPath stopped (stxObject branch)
                    , quarantineDir stopped </> (UUID.toString (stxObject branch) <> ".owl")
                    ]
                    \file -> do
                        createDirectoryIfMissing True (takeDirectory file)
                        BS.writeFile file bytes
                partial <- loaded stopped
                reportUnreachable (storedReport partial) `shouldBe` [txId (committedTx theirs)]
                -- 次の同期の巡で続きを行う（新しい受信がなくても）
                _ <- mergeInTurn testKeys stopped testPeer 0
                finished <- loaded stopped
                (canonicalOf finished == canonicalOf whole) `shouldBe` True
                reportUnreachable (storedReport finished) `shouldBe` []
                listQuarantine stopped `shouldReturn` []

        it "rejects a rolled-back manifest" \root -> do
            h <- closingHistory
            case recordedTxs h of
                first' : second : _ -> do
                    saveAll root [first']
                    old <- ownManifestBytes testKeys root testPeer >>= maybe (fail "no manifest") pure
                    append root [txId (fst first')] second
                    receiveManifest testKeys root testPeer testPeer (snd old) `shouldReturn` Right False
                    book <- maybe (fail "no book") pure . storedBookId =<< loaded root
                    manifest <-
                        loadManifest testKeys root book testPeer testPeer >>= \case
                            Right (Just (m, _)) -> pure m
                            other -> fail ("manifest: " <> show other)
                    manifestSeq manifest `shouldBe` 2
                _ -> expectationFailure "history too short"

    describe "AC-085 決定論的統合 Tx と Attestation" do
        it "merges diverged branches and records this terminal's attestation" \root -> do
            _ <- divergedFacts root
            storedTips <$> loaded root >>= (`shouldSatisfy` ((== 2) . length))
            mergeIfPossible testKeys root testPeer `shouldReturn` Right Nothing
            tips <- storedTips <$> loaded root
            length tips `shouldBe` 1
            case tips of
                [mergeTx] -> attestationFor testKeys root testPeer mergeTx `shouldReturn` [testPeer]
                _ -> expectationFailure "not merged"

        it "rejects a forged merge transaction that is not the deterministic merge" \root -> do
            (a, b) <- divergedFacts root
            stored <- loaded root
            let
                book = maybe (Id UUID.nil) id (storedBookId stored)
                forged =
                    TxHeader {
                        txBook = book
                        , txId = mkId 9200
                        , txLink = Merges (a :| [b]) [b]
                        , txActor = System "owl-merge/1"
                        , txRecordedAt = UTCTime (fromGregorian 1970 1 1) 0
                        }
                digestOf t = stxDigest <$> Map.lookup t (storedTxs stored)
            Id objectId <- generateId
            body <- either (fail . show) pure (encodeTxBody digestOf UUID.nil (Epoch 1) forged [])
            bytes <- sealObject testKeys testPeer objectId book "Tx" body
            receiveObject testKeys root testPeer otherPeer objectId (LBS.toStrict bytes)
                >>= either (fail . show) (const (pure ()))
            items <- listQuarantine root
            map quarantinedReason items `shouldBe` [Just DagViolation]
            storedTips <$> loaded root >>= (`shouldSatisfy` ((== 2) . length))

    describe "AC-086 競合の確認と解決 Tx" do
        it "reports the conflict and resolves it without deleting the excluded branch" \root -> do
            h <- closingHistory
            let
                txs = recordedTxs h
            saveAll root txs
            a <- forkAccount 410 "5196" (historyState h)
            tip <- lastOf "the saved Txs" txs
            append root [txId (fst tip)] (recorded a)
            b <- forkAccount 411 "5195" (historyState h)
            placeBranch root (recorded b)
            conflicts <- syncConflicts testKeys root testPeer >>= either (fail . show) pure
            conflicts `shouldSatisfy` maybe False (const True)
            resolveConflict
                testKeys
                root
                testPeer
                (declaredUser "owner")
                Nothing
                (txId (committedTx a))
                "科目表の変更を残す"
                `shouldReturn` Right ()
            stored <- loaded root
            length (storedTips stored) `shouldBe` 1
            -- 除外した系列の Tx は正本に残る
            Map.member (txId (committedTx b)) (storedTxs stored) `shouldBe` True
            syncConflicts testKeys root testPeer `shouldReturn` Right Nothing
        it "13.18 P-14 a cache that covers a branch excluded later gives the same book as a full replay" \_ ->
            for_ [True, False] \keepsFirst -> withTempDir \inner -> do
                h <- closingHistory
                let
                    txs = recordedTxs h
                saveAll inner txs
                a <- forkAccount 410 "5196" (historyState h)
                tip <- lastOf "the saved Txs" txs
                append inner [txId (fst tip)] (recorded a)
                b <- forkAccount 411 "5195" (historyState h)
                placeBranch inner (recorded b)
                -- 二つの系列を含む状態が、解決の前にキャッシュに書かれている
                diverged <- loaded inner
                doesFileExist (stateCachePath inner) `shouldReturn` True
                let
                    (kept, dropped) = if keepsFirst then (a, b) else (b, a)
                resolveConflict
                    testKeys
                    inner
                    testPeer
                    (declaredUser "owner")
                    Nothing
                    (txId (committedTx kept))
                    "残す系列を選んだ"
                    `shouldReturn` Right ()
                cached <- loaded inner
                full <- Tx.loadBookFull testKeys inner testPeer >>= either (fail . show) pure
                storedState cached `shouldBe` storedState full
                bookChart (storedState cached) `shouldBe` bookChart (committedState kept)
                bookChart (storedState cached) `shouldNotBe` bookChart (committedState dropped)
                bookChart (storedState diverged) `shouldNotBe` bookChart (storedState cached)


-- | 失効の境界の判定に使う最小限の Tx（番号・作成者・Epoch・親の番号・イベント）。
revocationTx :: Int -> UUID.UUID -> Natural -> [Int] -> [DomainEvent] -> TxBody
revocationTx n author epoch parents events =
    TxBody {
        bodyHeader =
            TxHeader (mkId 900) (mkId n) link (declaredUser "test") (UTCTime (fromGregorian 2027 1 1) 0)
        , bodyPeer = author
        , bodyEpoch = Epoch epoch
        , bodyParents = Map.fromList [(mkId p, sha256Text "parent") | p <- parents]
        , bodyEvents = events
        , bodyCredentialProofs = []
        , bodyMigratedFrom = Nothing
        }
    where
        link = case parents of
            [] -> Genesis
            [p] -> Follows (mkId p)
            p : ps -> Merges (mkId p :| map mkId ps) []
