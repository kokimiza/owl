{- | 3 台以上の帳簿の同期（設計書 9.8.3・9.11.4）。

ペアリングに立ち会わなかった端末は、後から加わった端末の署名公開鍵と、更新された暗号鍵を、同期で届いた記録だけから
受け取る。各端末は別々の帳簿のフォルダと鍵の置き場を持ち、参加・失効・受信は本物の経路を通る（hushway は使わない）。
-}
module Infrastructure.Sync.MembersSpec (spec) where

import Data.Foldable (for_)
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.List (isSuffixOf, sort)
import Data.UUID.Types (UUID)
import System.FilePath ((</>))
import Test.Hspec

import Data.ByteString qualified as BS
import Data.Set qualified as Set

import Application.Command.Book.CreateBook (createBook)
import Application.Command.Fact.RecordFact (recordFact)
import Application.Port.Fact.RecordFact
import Domain.Fact (InitialFactStatus (..))
import Domain.Membership (MemberRole (..))
import Domain.Shared.Actor (declaredUser)
import Domain.Shared.Id (Id (..))
import Domain.Shared.Reason (Reason, mkReason)
import Infrastructure.Crypto.KeyStore (KeyStore (..))
import Infrastructure.IdGen (generateId)
import Infrastructure.Membership (ensurePeerKeys)
import Infrastructure.OpenBook
import Infrastructure.Store.Tx (loadBook, storedTips)
import Infrastructure.Sync.Store
import Support.AppFixtures (createRequest, purchaseContent)
import Support.ApprovalBook (accepted)
import Support.Fixtures (assured, expectJust)
import Support.Store (memoryKeyStore)
import Support.TempDir (copyDirectory, withTempDir)


-- | 一台の端末：Peer ID・鍵の置き場・帳簿のフォルダ。
data Device = Device {
    devicePeer :: UUID
    , deviceKeys :: KeyStore
    , deviceRoot :: FilePath
    }


spec :: Spec
spec = parallel $ describe "FR-SYN-005 FR-SYN-006 3 台以上の構成員と鍵" do
    it "accepts the Txs of a device that joined later, whose pairing this device did not attend" $
        withThree \_ _ second third -> do
            record third
            deliver id third second
            second `hasEverythingOf` third
    it "promotes a chain of registrations completely whichever object arrives last" $
        withThree \_ owner second _ -> do
            deliver reverse owner second
            second `hasEverythingOf` owner
    it "FR-MEM-004 reads the records written with the key renewed at a revocation" $
        withThree \code owner second third -> do
            deliver id owner second
            session <- open owner
            _ <- revokeWithRotation session (Id (devicePeer third)) lost code >>= accepted
            record owner
            deliver id owner second
            second `hasEverythingOf` owner
            -- 新しい鍵で自分も書ける
            record second
    for_ [("in order", id), ("in reverse", reverse)] \(name, order) ->
        it ("FR-MEM-004 can write at once after a revocation whose Tx and new key arrived " <> name) $
            withThree \code owner second third -> do
                deliver id owner second
                session <- open owner
                _ <- revokeWithRotation session (Id (devicePeer third)) lost code >>= accepted
                deliver order owner second
                record second
                deliver id second owner
                owner `hasEverythingOf` second
    it
        "NFR-REL-001 takes in the renewed key later when it stopped between storing the key and adopting it"
        $ withThree \code owner second third -> do
            deliver id owner second
            session <- open owner
            _ <- revokeWithRotation session (Id (devicePeer third)) lost code >>= accepted
            deliver id owner second
            -- 正本には鍵の配布があるのに、鍵の置き場には新しい鍵がない
            interrupted <- withoutNewKeys (deviceKeys second)
            let
                stopped = second {deviceKeys = interrupted}
            record owner
            deliver id owner stopped
            stopped `hasEverythingOf` owner
            record stopped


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


record :: Device -> IO ()
record d = do
    session <- open d
    _ <-
        runUseCase session (\env st -> recordFact env st purchaseRequest)
            >>= accepted
    pure ()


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


-- | @from@ にあって @to@ にない保存オブジェクトを、一度ずつ届ける。
deliver :: ([UUID] -> [UUID]) -> Device -> Device -> IO ()
deliver order from to = do
    have <- syncInventory (deviceRoot to)
    offered <- syncInventory (deviceRoot from)
    for_ (order (sort (filter (`notElem` have) offered))) \objectId -> do
        -- 相手の Quarantine にあるだけのものは渡されない
        held <- syncObjectBytes (deviceRoot from) objectId
        for_ held \bytes ->
            receiveObject (deviceKeys to) (deviceRoot to) (devicePeer to) (devicePeer from) objectId bytes
                >>= accepted


tipsOf :: Device -> IO [String]
tipsOf d = map show . storedTips <$> (loadBook (deviceKeys d) (deviceRoot d) (devicePeer d) >>= accepted)


hasEverythingOf :: Device -> Device -> Expectation
hasEverythingOf to from = do
    waiting <- listQuarantine (deviceRoot to)
    map quarantinedReason waiting `shouldBe` []
    actual <- tipsOf to
    expected <- tipsOf from
    actual `shouldBe` expected
