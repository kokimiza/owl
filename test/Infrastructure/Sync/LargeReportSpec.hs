{- | 確定報告書の同期（設計書 9.11）：明細の多い帳簿で確定した報告書も、その後の記録も、もう一方の端末に届くこと。

ビルドした hushway を 2 つ動かし、実際の帳簿 2 つを同期させる。
-}
module Infrastructure.Sync.LargeReportSpec (spec) where

import Control.Concurrent.Chan (newChan, readChan, writeChan)
import Control.Monad (foldM)
import Data.Foldable (for_)
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.Text (Text)
import Data.Time.Calendar (fromGregorian)
import System.Timeout (timeout)
import Test.Hspec

import Data.Text qualified as T

import Application.Command.Journal.CreateDraftJournal (createDraftJournal)
import Application.Command.Journal.PostJournal (postJournal)
import Application.Command.Reporting.FinalizeReport (finalizeReport)
import Application.Command.Transaction.RecordTransaction (recordTransaction)
import Application.Port.Journal.CreateDraftJournal
import Application.Port.Journal.PostJournal
import Application.Port.Reporting.FinalizeReport
import Domain.Book.Account (Side (..))
import Domain.Ledger.Journal (EntryKind (..))
import Domain.Reporting (ReportBasis (..), ReportKind (..))
import Infrastructure.Engine
import Infrastructure.Ipc.Message (Address, Discovery (NoDiscovery), parseAddress)
import Infrastructure.Membership (membershipAuthenticator)
import Infrastructure.OpenBook (openedTxHistory, runUseCase)
import Infrastructure.Sync.Handler (bookSyncHandler)
import Query.NetworkPulse
import Support.AppFixtures (purchase)
import Support.ApprovalBook (accepted)
import Support.Devices (Device (..), deliver, open, withThree)
import Support.History.Recorder (line)
import Support.Platform (hushwayExecutable)


spec :: Spec
spec = describe "9.11 確定報告書の同期" do
    for_ [("a few lines", 1, 10), ("more lines than one message can carry", 14, 10000)] \(label, entries, linesEach) ->
        it ("FR-SYN-006 delivers a finalized report of " <> label <> ", and what is recorded after it") $
            withThree \_ owner _ receiver -> do
                initial <- open owner
                let
                    post book n = do
                        (drafted, draft) <-
                            runUseCase
                                book
                                ( \e s ->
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
                                )
                                >>= accepted
                        fst
                            <$> ( runUseCase
                                    drafted
                                    (\e s -> postJournal e s (PostJournalRequest (responseDraftEntry draft) [] Nothing))
                                    >>= accepted
                                )
                posted <- foldM post initial [1 .. entries]
                deliver id owner receiver
                shared <- open receiver
                length (openedTxHistory shared) `shouldBe` length (openedTxHistory posted)
                (finalized, _) <-
                    runUseCase
                        posted
                        ( \e s ->
                            finalizeReport
                                e
                                s
                                (FinalizeReportRequest TrialBalance (AsOf (fromGregorian 2027 12 31)) PostedOnly Nothing [] Nothing)
                        )
                        >>= accepted
                (afterReport, _) <- runUseCase finalized (\e s -> recordTransaction e s purchase) >>= accepted
                let
                    wanted = length (openedTxHistory posted) + 2
                exchange owner receiver wanted `shouldReturn` wanted
                received <- open receiver
                (openedTxHistory received == openedTxHistory afterReport) `shouldBe` True


-- | 報告書とその後の記録を実際の通信路で届ける。
exchange :: Device -> Device -> Int -> IO Int
exchange mine theirs wanted = do
    exe <- hushwayExecutable
    any0 <- address "0"
    addresses <- newChan
    received <- newChan
    drained <- newIORef False
    let
        handlerFor d = bookSyncHandler (deviceKeys d) (deviceRoot d) (devicePeer d) (deviceActor d)
    myHandler <- handlerFor mine
    theirHandler <- handlerFor theirs
    let
        config d handler dial =
            EngineConfig
                exe
                (devicePeer d)
                any0
                dial
                (membershipAuthenticator (deviceKeys d) (deviceRoot d) (devicePeer d))
                NoDiscovery
                handler
        heard = \case
            Listening at -> writeChan addresses at
            _ -> pure ()
        count = length . openedTxHistory <$> open theirs
        watching =
            theirHandler {
                syncDrain = syncDrain theirHandler >> writeIORef drained True
                , syncParcel = \from bytes -> do
                    cut <- syncParcel theirHandler from bytes
                    writeChan received ()
                    pure cut
                }
        -- 伝文が届くたびにだけ件数を確認する。待っている間に帳簿全体を読み直さない。
        settle = do
            readChan received
            now <- count
            if now >= wanted then pure now else settle
    result <- withEngine (config mine myHandler []) (EngineEvents heard (const (pure ()))) \_ -> do
        at <- timeout 10000000 (readChan addresses) >>= maybe (fail "not listening") pure
        dial <- maybe (fail "address") pure (parseAddress at)
        withEngine
            (config theirs watching [dial])
            (EngineEvents (const (pure ())) (const (pure ())))
            \_ ->
                -- 最初の接続に失敗すると、hushway は 30 秒待ってからつなぎ直す（9.9.2）。それを越えるまで待つ
                timeout 180000000 settle >>= maybe (fail "report did not arrive") pure
    readIORef drained `shouldReturn` True
    pure result
    where
        address :: Text -> IO Address
        address port = maybe (fail "address") pure (parseAddress ("127.0.0.1:" <> port))
