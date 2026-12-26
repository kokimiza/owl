{- | 一冊の帳簿を持つ数台の端末（テスト用）。各端末は別々の帳簿のフォルダと鍵の置き場を持ち、参加・失効・受信は
本物の経路を通る（hushway は使わない）。
-}
module Support.Devices where

import Control.Monad (mfilter)
import Data.ByteString (ByteString)
import Data.Foldable (for_, sequenceA_)
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.List (isSuffixOf, sort)
import Data.Maybe (isJust)
import Data.UUID.Types (UUID)
import Data.Word (Word32, Word64)
import System.FilePath ((</>))
import Test.Hspec

import Data.Aeson qualified as Aeson
import Data.ByteString qualified as BS
import Data.Set qualified as Set

import Application.Command.Book.CreateBook (createBook)
import Application.Command.Fact.RecordFact (recordFact)
import Application.Port.Fact.RecordFact
import Domain.Event (DomainEvent (..))
import Domain.Fact (InitialFactStatus (..))
import Domain.Membership (MemberRole (..), MembershipEvent (..))
import Domain.Shared.Actor (declaredUser)
import Domain.Shared.Id (Id (..))
import Domain.Shared.Reason (Reason, mkReason)
import Infrastructure.Codec (TxBody (..))
import Infrastructure.Crypto.KeyStore (KeyStore (..))
import Infrastructure.IdGen (generateId)
import Infrastructure.Membership (ensurePeerKeys)
import Infrastructure.OpenBook
import Infrastructure.Store.Manifest (loadCheckpoint, saveCheckpoint)
import Infrastructure.Store.Tx (StoredBook (..), loadBook, storedTips)
import Infrastructure.Sync.Store
import Support.AppFixtures (createRequest, purchaseContent)
import Support.ApprovalBook (accepted)
import Support.Fixtures (assured, expectJust)
import Support.Store (memoryKeyStore, withOwnCheckpoints)
import Support.TempDir (copyDirectory, withTempDir)

import Infrastructure.Crypto.Envelope qualified as Envelope


-- | 一台の端末：Peer ID・鍵の置き場・帳簿のフォルダ。
data Device = Device {
    devicePeer :: UUID
    , deviceKeys :: KeyStore
    , deviceRoot :: FilePath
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
    _ <- runUseCase empty (\env st -> createBook env st createRequest) >>= accepted
    second <- join owner (root </> "second")
    third <- join owner (root </> "third")
    run code owner second third


newDevice :: FilePath -> IO Device
newDevice root = do
    Id peer <- generateId
    keys <- memoryKeyStore
    pure (Device peer keys root)


open :: Device -> IO OpenBook
open d = openBook (deviceKeys d) (devicePeer d) (declaredUser "owner") (deviceRoot d) >>= accepted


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
            >>= either (fail . show . fst) pure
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
    book <-
        loadBook (deviceKeys d) (deviceRoot d) (devicePeer d)
            >>= accepted
            >>= expectJust "the book" . storedBookId
    checkpoint <-
        loadCheckpoint (deviceKeys d) book (devicePeer d) >>= accepted >>= expectJust "the checkpoint"
    frozen <- withOwnCheckpoints (deviceKeys d)
    saveCheckpoint frozen book (devicePeer d) checkpoint `shouldReturn` True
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
isKeyEnvelope = isJust . Aeson.decodeStrict @Aeson.Value


keyVersionOf :: Device -> UUID -> IO Word32
keyVersionOf d objectId =
    syncObjectBytes (deviceRoot d) objectId >>= expectJust "an object" >>= keyVersionIn


manifestOf :: Device -> IO (Maybe (Word64, ByteString))
manifestOf d = ownManifestBytes (deviceKeys d) (deviceRoot d) (devicePeer d)


keyVersionIn :: ByteString -> IO Word32
keyVersionIn bytes = Envelope.keyVersion . fst <$> accepted (Envelope.inspectHeader bytes)


-- | @from@ にあって @to@ にない保存オブジェクトを、一度ずつ届ける。
deliver :: ([UUID] -> [UUID]) -> Device -> Device -> IO ()
deliver = deliverSome (const True)


-- | 'deliver' のうち、バイト列が条件に合うものだけを届ける。
deliverWhere :: (ByteString -> Bool) -> Device -> Device -> IO ()
deliverWhere wanted = deliverSome wanted id


deliverSome :: (ByteString -> Bool) -> ([UUID] -> [UUID]) -> Device -> Device -> IO ()
deliverSome wanted order from to = do
    have <- syncInventory (deviceRoot to)
    offered <- syncInventory (deviceRoot from)
    for_ (order (sort (filter (`notElem` have) offered))) \objectId -> do
        -- 相手の Quarantine にあるだけのものは渡されない
        held <- syncObjectBytes (deviceRoot from) objectId
        for_ (mfilter wanted held) \bytes ->
            receiveObject (deviceKeys to) (deviceRoot to) (devicePeer to) (devicePeer from) objectId bytes
                >>= accepted


-- | すべての組の間で、互いに持っていないものを届ける。
deliverAll :: [Device] -> IO ()
deliverAll devices =
    sequenceA_ [deliver id from to | from <- devices, to <- devices, devicePeer from /= devicePeer to]


-- | 受信が落ち着いたとき（9.11.7）。
settle :: Device -> IO ()
settle d = mergeIfPossible (deviceKeys d) (deviceRoot d) (devicePeer d) `shouldReturn` Right Nothing


tipsOf :: Device -> IO [String]
tipsOf d = map show . storedTips <$> (loadBook (deviceKeys d) (deviceRoot d) (devicePeer d) >>= accepted)


hasEverythingOf :: Device -> Device -> Expectation
hasEverythingOf to from = do
    waiting <- listQuarantine (deviceRoot to)
    map quarantinedReason waiting `shouldBe` []
    actual <- tipsOf to
    expected <- tipsOf from
    actual `shouldBe` expected
