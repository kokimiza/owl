-- | 仮想帳簿（設計書 6.24.8、MG16・MG17）のテスト。
module Domain.SandboxSpec (spec) where

import Data.Foldable (for_, toList)
import Data.Time.Clock (UTCTime (..), secondsToDiffTime)
import Test.Hspec

import Domain.Book (BookState, TxHeader (..), TxLink (..), bookLedger)
import Domain.Book.Settings (BookEvent (BookCreated))
import Domain.Book.TxHistory (TxHistory, replay)
import Domain.Event (DomainEvent (..))
import Domain.Ledger.JournalEntry (deriveNetByAccount)
import Domain.Management.Tags (SandboxId)
import Domain.Sandbox
import Domain.Shared.Id (Id, Kind (KTx))
import Query.Diff (SemanticDiff (..))
import Query.Log (LogEntry (logTx))
import Query.SandboxView
import Support.Fixtures
import Support.History (historyState, historyTxs, richHistory)

import Domain.Label qualified as Label


sandbox1 :: SandboxId
sandbox1 = mkId 800001


createdAt :: UTCTime
createdAt = UTCTime (day 2027 4 1) (secondsToDiffTime 0)


-- | 実際の履歴。どのイベントを仮想帳簿に置けるかを、保存した形のイベントで確かめる。
historyOf :: IO (TxHistory, BookState)
historyOf = do
    h <- richHistory
    pure (map (fmap toList) (historyTxs h), historyState h)


-- | 何件か先の Tx まで進めた履歴の、末端。
tipOf :: TxHistory -> IO (Id 'KTx)
tipOf txs = txId . fst <$> lastOf "the history" txs


named :: Id 'KTx -> SandboxBook
named base = assured (either (const Nothing) Just (createSandbox sandbox1 "試算" base createdAt))


-- | @parent@ に続く Tx のヘッダ。
following :: TxHistory -> Id 'KTx -> Id 'KTx -> IO TxHeader
following txs parent tx = do
    (header, _) <- lastOf "the history" txs
    pure header {txId = tx, txLink = Follows parent}


labelled :: DomainEvent
labelled =
    LabelEvent
        (Label.LabelAttached (assured (either (const Nothing) Just (Label.mkLabelName "試算"))) (mkId 1))


spec :: Spec
spec = do
    describe "MG16 仮想帳簿の Tx" $ do
        it "follows the base first and then the last Tx of the sandbox, and keeps them in order" $ do
            (txs, _) <- historyOf
            base <- tipOf txs
            one <- following txs base (mkId 1)
            two <- following txs (mkId 1) (mkId 2)
            let
                empty = named base
            sandboxHead empty `shouldBe` base
            first <- expectRight "a recorded Tx" (recordInSandbox one [labelled] empty)
            second <- expectRight "a recorded Tx" (recordInSandbox two [labelled] first)
            sandboxHead second `shouldBe` mkId 2
            map (txId . fst) (sandboxTxs second) `shouldBe` [mkId 1, mkId 2]
            recordInSandbox two [labelled] empty `shouldBe` Left SandboxTxNotNext
            recordInSandbox one [labelled] first `shouldBe` Left SandboxTxNotNext

        it "sees only the ancestors of the base, not what was recorded later" $ do
            (txs, state) <- historyOf
            base <-
                expectJust "a Tx in the middle" (lookup (length txs `div` 2) (zip [0 ..] (map (txId . fst) txs)))
            one <- following txs base (mkId 1)
            sandbox <- expectRight "a recorded Tx" (recordInSandbox one [labelled] (named base))
            let
                seen = map (txId . fst) (sandboxHistory txs sandbox)
            seen `shouldContain` [base, mkId 1]
            length seen `shouldBe` length txs `div` 2 + 2
            simulated <- expectRight "a replay" (replay (sandboxHistory txs sandbox))
            deriveNetByAccount (bookLedger simulated) `shouldNotBe` deriveNetByAccount (bookLedger state)

        it "needs a name" $
            for_ ["", "  "] \blank ->
                createSandbox sandbox1 blank (mkId 1) createdAt `shouldBe` Left BlankSandboxName

    describe "MG17 正本でだけ受け付ける記録" $ do
        it "refuses reports, closings, membership, actors and erasures, and accepts everything else" $ do
            (txs, _) <- historyOf
            base <- tipOf txs
            one <- following txs base (mkId 1)
            let
                expected = \case
                    ReportEvent _ -> Just SandboxNotIssuable
                    ClosingEvent _ -> Just SandboxCanonicalOnly
                    MembershipEvent _ -> Just SandboxCanonicalOnly
                    ActorEvent _ -> Just SandboxCanonicalOnly
                    RedactionEvent _ -> Just SandboxCanonicalOnly
                    BookEvent (BookCreated _) -> Just SandboxCanonicalOnly
                    _ -> Nothing
                events = concatMap snd txs
                outcome event = either Just (const Nothing) (recordInSandbox one [event] (named base))
            -- 断るもの・受け付けるものの両方が、履歴に実際にあること
            [e | e@(ReportEvent _) <- events] `shouldSatisfy` (not . null)
            [e | e@(ClosingEvent _) <- events] `shouldSatisfy` (not . null)
            [e | e@(MembershipEvent _) <- events] `shouldSatisfy` (not . null)
            [e | e@(JournalEvent _) <- events] `shouldSatisfy` (not . null)
            [e | e@(PolicyEvent _) <- events] `shouldSatisfy` (not . null)
            for_ events \event -> outcome event `shouldBe` expected event

        it "refuses the whole Tx when one of its events is refused" $ do
            (txs, _) <- historyOf
            base <- tipOf txs
            one <- following txs base (mkId 1)
            closed <- expectJust "a closing" (firstOf [e | (_, es) <- txs, e@(ClosingEvent _) <- es])
            recordInSandbox one [labelled, closed] (named base) `shouldBe` Left SandboxCanonicalOnly

    describe "FR-MGT-008 正本との差分" $ do
        it "is empty and current when nothing was recorded on either side" $ do
            (txs, state) <- historyOf
            base <- tipOf txs
            let
                view = sandboxView Nothing mempty txs [base] state state (named base)
            isStale view `shouldBe` False
            viewDiff view `shouldBe` SemanticDiff [] [] [] [] Nothing
            (viewName view, viewBase view) `shouldBe` ("試算", base)

        it "shows the Tx recorded after the base as missing, and the balances they changed" $ do
            (txs, state) <- historyOf
            base <-
                expectJust "a Tx in the middle" (lookup (length txs `div` 2) (zip [0 ..] (map (txId . fst) txs)))
            tip <- tipOf txs
            one <- following txs base (mkId 1)
            sandbox <- expectRight "a recorded Tx" (recordInSandbox one [labelled] (named base))
            simulated <- expectRight "a replay" (replay (sandboxHistory txs sandbox))
            let
                view = sandboxView Nothing mempty txs [tip] state simulated sandbox
                diff = viewDiff view
            isStale view `shouldBe` True
            map logTx (diffAdded diff) `shouldBe` [mkId 1]
            length (diffMissing diff) `shouldBe` length txs - length txs `div` 2 - 1
            diffBalances diff `shouldSatisfy` (not . null)
            viewTips view `shouldBe` [tip]
    where
        firstOf = \case
            x : _ -> Just x
            [] -> Nothing
