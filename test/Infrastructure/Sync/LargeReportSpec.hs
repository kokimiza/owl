{- | 確定報告書の同期（設計書 9.11）：明細の多い帳簿で確定した報告書も、その後の記録も、もう一方の端末に届くこと。

ビルドした hushway を 2 つ動かし、実際の帳簿 2 つを同期させる。
-}
module Infrastructure.Sync.LargeReportSpec (spec) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.Chan (newChan, readChan, writeChan)
import Control.Monad (void)
import Data.Foldable (for_)
import Data.Maybe (listToMaybe)
import Data.Text (Text)
import Data.Time.Calendar (fromGregorian)
import Data.Time.Clock (UTCTime (..))
import Data.UUID.Types (UUID)
import System.Timeout (timeout)
import Test.Hspec

import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T
import Data.UUID.Types qualified as UUID

import Application.Command.Book.CreateBook (createBook)
import Application.Command.Journal.CreateDraftJournal (createDraftJournal)
import Application.Command.Journal.PostJournal (postJournal)
import Application.Command.Membership.AddPeer (addPeer)
import Application.Command.Membership.InvitePeer (invitePeer)
import Application.Command.Reporting.FinalizeReport (finalizeReport)
import Application.Port.Journal.CreateDraftJournal
import Application.Port.Journal.PostJournal
import Application.Port.Membership.AddPeer
import Application.Port.Membership.InvitePeer
import Application.Port.Reporting.FinalizeReport
import Domain.Book (TxHeader (..))
import Domain.Book.Account (Side (..))
import Domain.Ledger.Journal (EntryKind (..))
import Domain.Membership (MemberRole (Bookkeeper), hashInvitationSecret, mkInvitationSecret)
import Domain.Reporting (ReportBasis (..), ReportKind (..))
import Domain.Shared.Actor (declaredUser)
import Domain.Shared.Id (Id (..))
import Infrastructure.Engine
import Infrastructure.Ipc.Message
import Infrastructure.Store.Tx (StoredBook (..), loadBook)
import Infrastructure.Sync.Handler (bookSyncHandler)
import Infrastructure.Sync.Store (listQuarantine)
import Infrastructure.Sync.Store.Fixture
import Query.NetworkPulse
import Support.AppFixtures (createRequest)
import Support.Fixtures (expectJust, lastOf)
import Support.History (History (..), commit, recording)
import Support.History.Membership (memberExchange, memberKey)
import Support.History.Recorder (line)
import Support.Platform (hushwayExecutable)
import Support.Store (deviceKeyStore, otherPeer, testPeer)
import Support.TempDir (copyDirectory, withTempDir)


spec :: Spec
spec = describe "9.11 確定報告書の同期" do
    for_ [("a few lines", 1, 10), ("more lines than one message can carry", 14, 10000)] \(label, entries, linesEach) ->
        it ("FR-SYN-006 delivers a finalized report of " <> label <> ", and what is recorded after it") $
            withTempDir \mine -> withTempDir \theirs -> do
                base <- history entries linesEach
                saveAll mine base
                copyDirectory mine theirs
                (tip, _) <- lastOf "the shared records" base
                h <- withReport entries linesEach
                let
                    later = drop (length base) (recordedTxs h)
                report <- expectJust "a report" (listToMaybe later)
                append mine [txId tip] report
                fact <- forkFact 900 "報告書の後の記録" (historyState h)
                append mine [txId (fst report)] (recorded fact)
                wanted <- Map.keysSet . storedTxs <$> loaded mine
                received <- exchange mine theirs (Set.size wanted)
                held <- length <$> listQuarantine theirs
                (received, held) `shouldBe` (length base + 2, 0)
    where
        history entries linesEach = recordedTxs <$> recording (posted entries linesEach)
        withReport entries linesEach = recording \r -> do
            posted entries linesEach r
            void $ commit r "finalize" \e s ->
                finalizeReport
                    e
                    s
                    (FinalizeReportRequest TrialBalance (AsOf (fromGregorian 2027 12 31)) PostedOnly Nothing [] Nothing)
        posted entries linesEach r = do
            _ <- commit r "create book" \e s -> createBook e s createRequest
            secret <- expectJust "an invitation secret" (mkInvitationSecret (BS.replicate 32 9))
            invited <- commit r "invite" \e s ->
                invitePeer
                    e
                    s
                    (InvitePeerRequest (UTCTime (fromGregorian 2027 3 2) 0) (hashInvitationSecret secret))
            _ <- commit r "add peer" \e s ->
                addPeer
                    e
                    s
                    ( AddPeerRequest
                        (responseInvite invited)
                        secret
                        (Id otherPeer)
                        (memberKey 4)
                        (memberExchange 5)
                        Bookkeeper
                    )
            for_ [1 .. entries] \n -> do
                draft <- commit r "draft" \e s ->
                    createDraftJournal
                        e
                        s
                        ( CreateDraftJournalRequest
                            Regular
                            (fromGregorian 2027 3 1)
                            ("まとめた仕訳 " <> T.show (n :: Int))
                            ( concat
                                ( replicate
                                    (linesEach `div` 2)
                                    [line "5110" Debit (500 + toInteger n), line "1012" Credit (500 + toInteger n)]
                                )
                            )
                            "手入力"
                            Nothing
                        )
                commit r "post" \e s -> postJournal e s (PostJournalRequest (responseDraftEntry draft) [] Nothing)


-- | 二つの帳簿を hushway でつなぎ、@wanted@ 件の Tx が受け取る側にそろうか、時間が尽きるまで待つ。そろった件数を返す。
exchange :: FilePath -> FilePath -> Int -> IO Int
exchange mine theirs wanted = do
    exe <- hushwayExecutable
    any0 <- address "0"
    myKeys <- deviceKeyStore
    theirKeys <- deviceKeyStore
    addresses <- newChan
    myHandler <- bookSyncHandler myKeys mine testPeer (declaredUser "owner")
    theirHandler <- bookSyncHandler theirKeys theirs otherPeer (declaredUser "owner")
    let
        config self handler dial =
            EngineConfig
                exe
                self
                any0
                dial
                (testAuth self)
                NoDiscovery
                handler
        heard = \case
            Listening at -> writeChan addresses at
            _ -> pure ()
        count = either (const 0) (Map.size . storedTxs) <$> loadBook theirKeys theirs otherPeer
        settle n
            | n == (0 :: Int) = count
            | otherwise = do
                now <- count
                if now >= wanted then pure now else threadDelay 500000 *> settle (n - 1)
    withEngine (config testPeer myHandler []) (EngineEvents heard (const (pure ()))) \_ -> do
        at <- timeout 10000000 (readChan addresses) >>= maybe (fail "not listening") pure
        dial <- maybe (fail "address") pure (parseAddress at)
        withEngine
            (config otherPeer theirHandler [dial])
            (EngineEvents (const (pure ())) (const (pure ())))
            \_ ->
                -- 最初の接続に失敗すると、hushway は 30 秒待ってからつなぎ直す（9.9.2）。それを越えるまで待つ
                settle 180
    where
        address :: Text -> IO Address
        address port = maybe (fail "address") pure (parseAddress ("127.0.0.1:" <> port))


-- | 試験用の認証（鍵の代わり。本番では使わない）。
testAuth :: UUID -> Authenticator
testAuth self =
    Authenticator
        (\e _ _ -> pure (Just (exporterBytes e <> bytesOf self)))
        (\e _ claimed proof -> pure (proof == exporterBytes e <> bytesOf claimed))
        (\_ -> pure Nothing)
        (\_ _ -> pure Nothing)
    where
        bytesOf = LBS.toStrict . UUID.toByteString
