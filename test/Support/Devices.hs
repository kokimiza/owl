{- | 一冊の帳簿を持つ数台の端末（テスト用）。各端末は別々の帳簿のフォルダと鍵の置き場を持ち、参加・失効・受信は
本物の経路を通る（hushway は使わない）。
-}
module Support.Devices where

import Data.ByteString (ByteString)
import Data.Foldable (sequenceA_)
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.List (isSuffixOf, sort)
import Data.UUID.Types (UUID)
import Data.Word (Word32, Word64)
import Eyrie (localStore)
import System.FilePath ((</>))
import Test.Hspec

import Data.ByteString qualified as BS
import Data.Set qualified as Set

import Application.Command.Actor.Manage (addCredential, registerActor)
import Application.Command.Book.CreateBook (createBook)
import Application.Command.Fact.RecordFact (recordFact)
import Application.Port.Fact.RecordFact
import Domain.Actor (ActorClaim (..), NewCredential (..))
import Domain.Book (bookId, bookIdentity, bookMembership)
import Domain.Event (DomainEvent (..))
import Domain.Fact (InitialFactStatus (..))
import Domain.Membership
    ( MemberRole (..)
    , MembershipEvent (..)
    , membershipOrganization
    )
import Domain.Shared.Actor (Actor (..), declaredUser)
import Domain.Shared.Id (Id (..))
import Domain.Shared.Reason (Reason, mkReason)
import Infrastructure.Codec (TxBody (..))
import Infrastructure.Crypto.KeyStore (KeyStore (..), readCredential, writeCredential)
import Infrastructure.IdGen (generateId)
import Infrastructure.Lineage.Exchange (answering, greeting, receiving, settling)
import Infrastructure.Lineage.OriginalErasure (recordPeerReceipt)
import Infrastructure.Membership (ensurePeerKeys)
import Infrastructure.OpenBook
import Infrastructure.OpenBook.Session.Lineage (deskFor, recordFolder)
import Infrastructure.Store.Tx (StoredBook (..), loadBook)
import Infrastructure.Sync.Store
import Support.AppFixtures (createRequest, purchaseContent)
import Support.ApprovalBook (accepted, phone)
import Support.Fixtures (assured, expectJust)
import Support.PasskeyFixture (makeEvidence, testCredentialId, testPublicKey)
import Support.Store (memoryKeyStore, withOwnCheckpoints)
import Support.TempDir (copyDirectory, withTempDir)

import Domain.Actor qualified as Person
import Infrastructure.Crypto.Envelope qualified as Envelope


-- | 一台の端末：Peer ID・鍵の置き場・帳簿のフォルダ。
data Device = Device {
    devicePeer :: UUID
    , deviceKeys :: KeyStore
    , deviceRoot :: FilePath
    , deviceActor :: Actor
    , devicePresence :: Maybe Presence
    }


lost :: Reason
lost = assured (either (const Nothing) Just (mkReason "紛失"))


-- | Owner の端末に 2 台目・3 台目を順に参加させる。2 台目の複製は、3 台目の参加より前のもの。
withThree :: (RecoveryCode -> Device -> Device -> Device -> IO ()) -> IO ()
withThree run = withTempDir \root -> do
    owner <- newDevice (root </> "owner")
    code <- newRecoveryCode
    blank <- open owner
    empty <- prepareBook blank code >>= accepted
    (created, _) <- runUseCase empty (\env st -> createBook env st createRequest) >>= accepted
    organized <- ensureOrganization created >>= accepted
    -- 端末の登録には Owner の承認が要る。Owner とパスキーを登録し、確認の手段を持たせる
    (registered, code', actor) <-
        runRecoveryUseCase organized code noProof (\env st -> registerActor env st "Alice" Person.Owner)
            >>= accepted
    organization <-
        expectJust "an organization" (membershipOrganization (bookMembership (openedState registered)))
    let
        prove digest _ = Right . pure <$> makeEvidence organization digest True
    (_, code'', _) <-
        runRecoveryUseCase
            registered {openedActor = User (Registered actor)}
            code'
            prove
            (\env st -> addCredential env st actor (NewCredential testCredentialId testPublicKey "phone"))
            >>= accepted
    let
        owner' = owner {deviceActor = User (Registered actor), devicePresence = Just (phone actor)}
    second <- join owner' (root </> "second")
    third <- join owner' (root </> "third")
    -- Owner のパスキーは本人のもの。役割が上がった端末から参加させるときも、承認は同じ確認で受ける
    let
        withPresence d = d {deviceActor = User (Registered actor), devicePresence = Just (phone actor)}
    run code'' owner' (withPresence second) (withPresence third)
    where
        noProof _ _ = pure (Left PasskeyCredentialInvalid)


newDevice :: FilePath -> IO Device
newDevice root = do
    Id peer <- generateId
    keys <- memoryKeyStore
    pure (Device peer keys root (declaredUser "owner") Nothing)


open :: Device -> IO OpenBook
open d =
    fmap (\b -> b {openedPresence = devicePresence d})
        <$> openBook (deviceKeys d) (devicePeer d) (deviceActor d) (deviceRoot d)
        >>= accepted


-- | 招待から参加の確定まで（9.10.3）。参加する端末の複製は、参加の前に取ったもの。
join :: Device -> FilePath -> IO Device
join owner root = do
    joining <- newDevice root
    copyDirectory (deviceRoot owner) root
    session <- open owner
    (invited, terms, code) <- issueInvite session "127.0.0.1:47439" Bookkeeper >>= accepted
    let
        book@(Id repository) = termsBook terms
        exporter = BS.replicate 32 7
    (signing, exchange) <-
        ensurePeerKeys (deviceKeys joining) repository (devicePeer joining) >>= accepted
    request <-
        pairRequest (deviceKeys joining) (devicePeer joining) code signing exchange exporter
            >>= expectJust "a pair request"
    prepared <-
        admitJoiner invited terms (const (pure True)) exporter (devicePeer joining) request
            >>= either (fail . show) pure
    _ <-
        acceptPairResponse
            (deviceKeys joining)
            (devicePeer joining)
            root
            book
            code
            (devicePeer owner)
            (pendingResponse prepared)
            >>= accepted
    _ <- commitJoin prepared >>= accepted
    -- 参加した端末は、Owner と同期して自分の登録に追いつく
    deliver id owner joining
    pure joining


-- | すべての端末を失った後、@source@ の帳簿の複製から、復旧コードで新しい端末に戻す（9.8.5）。
recoveredFrom :: RecoveryCode -> Device -> IO (Device, Maybe PeerError)
recoveredFrom code source = do
    replacement <- newDevice (deviceRoot source <> "-replacement")
    copyDirectory (deviceRoot source) (deviceRoot replacement)
    recovering <-
        openForRecovery
            (deviceKeys replacement)
            (devicePeer replacement)
            (declaredUser "owner")
            (deviceRoot replacement)
            code
            >>= accepted
    recovered <- recoverOwnership recovering code Nothing >>= accepted
    pure (replacement, recoveredKeysPending recovered)


isRecoveryTx :: TxBody -> Bool
isRecoveryTx tx = or [True | MembershipEvent OwnerRecovered {} <- bodyEvents tx]


record :: Device -> IO ()
record d = do
    session <- open d
    _ <-
        runUseCase session (\env st -> recordFact env st purchaseRequest)
            >>= accepted
    pure ()


-- | @to@ が @from@ に Manifest を求め、答えを受け取る（9.11.2）。
exchangeManifests :: Device -> Device -> IO (Either StoreError Bool)
exchangeManifests from to = do
    (_, reply) <-
        manifestReply (deviceKeys from) (deviceRoot from) (devicePeer from) (devicePeer to)
            >>= expectJust "a reply"
    receiveManifestReply (deviceKeys to) (deviceRoot to) (devicePeer to) (devicePeer from) reply


suspicion :: Device -> IO (Maybe RollbackSign)
suspicion d =
    reportRollback . storedReport
        <$> (loadBook (deviceKeys d) (deviceRoot d) (devicePeer d) >>= accepted)


-- | いまの控えを持ち、以後は元の端末と控えを共有しない資格情報ストア。
frozenCredentials :: Device -> IO KeyStore
frozenCredentials d = do
    session <- open d
    book <-
        expectJust "the book" (bookIdentity (openedState session))
    let
        Id repository = bookId book
    witness <-
        readCredential (deviceKeys d) repository (devicePeer d) "witness"
            >>= accepted
            >>= expectJust "the witness copy"
    frozen <- withOwnCheckpoints (deviceKeys d)
    writeCredential frozen repository (devicePeer d) "witness" witness
        >>= accepted
    pure frozen


-- | 版 2 の鍵を、書き直すまでは持っていない置き場。
withoutNewKeys :: KeyStore -> IO KeyStore
withoutNewKeys real = do
    rewritten <- newIORef Set.empty
    pure
        KeyStore {
            fetchSecret = \name -> do
                again <- Set.member name <$> readIORef rewritten
                if any (`isSuffixOf` name) ["dek/2", "eek/2"] && not again
                    then pure (Right Nothing)
                    else fetchSecret real name
            , storeSecret = \name bytes -> do
                modifyIORef' rewritten (Set.insert name)
                storeSecret real name bytes
            }


purchaseRequest :: RecordFactRequest
purchaseRequest = RecordFactRequest Nothing purchaseContent AsConfirmed "手入力"


-- | 鍵の配布（平文の JSON の外側に署名を持つ）か。ほかの保存オブジェクトは暗号化の外殻を持つ。
isKeyEnvelope :: ByteString -> Bool
isKeyEnvelope = BS.isInfixOf "owl/record-key/1"


keyVersionOf :: Device -> UUID -> IO Word32
keyVersionOf d objectId =
    syncObjectBytes (deviceRoot d) objectId >>= expectJust "an object" >>= keyVersionIn


manifestOf :: Device -> IO (Maybe (Word64, ByteString))
manifestOf d = ownManifestBytes (deviceKeys d) (deviceRoot d) (devicePeer d)


keyVersionIn :: ByteString -> IO Word32
keyVersionIn bytes = Envelope.keyVersion . fst <$> accepted (Envelope.inspectHeader bytes)


-- | @from@ にあって @to@ にない保存オブジェクトを、一度ずつ届ける。
deliver :: ([ByteString] -> [ByteString]) -> Device -> Device -> IO ()
deliver = deliverSome (const True)


-- | 'deliver' のうち、バイト列が条件に合うものだけを届ける。
deliverWhere :: (ByteString -> Bool) -> Device -> Device -> IO ()
deliverWhere wanted = deliverSome wanted id


deliverSome :: (ByteString -> Bool) -> ([ByteString] -> [ByteString]) -> Device -> Device -> IO ()
deliverSome wanted order from to = do
    fromBook <- open from
    toBook <- open to
    book <- expectJust "a book" (openedRepository fromBook)
    fromLineage <- expectJust "a record" (openedLineage fromBook)
    fromChronicle <- expectJust "a chronicle" (openedChronicle fromBook)
    toLineage <- expectJust "a record" (openedLineage toBook)
    let
        fromDesk = deskFor (deviceKeys from) (devicePeer from) book
        toDesk = deskFor (deviceKeys to) (devicePeer to) book
        at = localStore (recordFolder (deviceRoot to))
    hello <- greeting toDesk toLineage >>= accepted
    parcels <- newIORef []
    _ <-
        answering
            fromDesk
            fromLineage
            (Id (devicePeer to))
            hello
            (\parcel -> modifyIORef' parcels (<> [parcel]))
            >>= accepted
    _ <-
        recordPeerReceipt
            (localStore (recordFolder (deviceRoot from)))
            fromDesk
            fromLineage
            fromChronicle
            (Id (devicePeer to))
            hello
            >>= accepted
    offered <- readIORef parcels
    received <-
        foldl'
            (\lineage parcel -> lineage >>= \held -> receiving toDesk at held parcel >>= accepted)
            (pure toLineage)
            (order (filter wanted offered))
    _ <- settling toDesk at received
    pure ()


-- | すべての組の間で、互いに持っていないものを届ける。
deliverAll :: [Device] -> IO ()
deliverAll devices =
    sequenceA_ [deliver id from to | from <- devices, to <- devices, devicePeer from /= devicePeer to]


-- | 受信が落ち着いたとき（9.11.7）。
settle :: Device -> IO ()
settle d = do
    book <- open d
    repository <- expectJust "a book" (openedRepository book)
    lineage <- expectJust "a record" (openedLineage book)
    _ <-
        settling
            (deskFor (deviceKeys d) (devicePeer d) repository)
            (localStore (recordFolder (deviceRoot d)))
            lineage
    _ <- mergeInTurn (deviceKeys d) (deviceRoot d) (devicePeer d) 100
    pure ()


tipsOf :: Device -> IO [String]
tipsOf d = sort . map show . openedTips <$> open d


hasEverythingOf :: Device -> Device -> Expectation
hasEverythingOf to from = do
    waiting <- listQuarantine (deviceRoot to)
    map quarantinedReason waiting `shouldBe` []
    actual <- tipsOf to
    expected <- tipsOf from
    actual `shouldBe` expected
