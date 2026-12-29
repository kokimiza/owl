-- | 競合の解決と、統合した帳簿の検証（設計書 9.11.7、MG3）のテスト。
module Domain.Book.Merge.ResolutionSpec (spec) where

import Data.Foldable (for_, toList)
import Data.List (sortOn)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Time.Calendar (fromGregorian)
import Test.Hspec

import Data.ByteString qualified as BS

import Application.Command.Env (Committed (..))
import Application.Command.Fact.RetractFact (retractFact)
import Application.Command.Fact.ReviseFact (reviseFact)
import Application.Command.Journal.CreateDraftJournal (createDraftJournal)
import Application.Command.Journal.PostJournal (postJournal)
import Application.Command.Journal.ReverseJournal (reverseJournal)
import Application.Command.Management.DraftReversal (draftReversal)
import Application.Port.Fact.RetractFact
import Application.Port.Fact.ReviseFact
import Application.Port.Journal.CreateDraftJournal
    ( CreateDraftJournalRequest (..)
    , CreateDraftJournalResponse (..)
    )
import Application.Port.Journal.PostJournal (PostJournalRequest (..))
import Application.Port.Journal.ReverseJournal (ReverseJournalRequest (..))
import Application.Port.Management.DraftReversal
import Application.Port.Resolve.Input (FactContentRequest (..), ReverseOnRequest (..))
import Domain.Book hiding (createBook)
import Domain.Book.Merge
import Domain.Book.Merge.Fixture
import Domain.Event (DomainEvent (..))
import Domain.Membership hiding (applyEvent)
import Domain.Shared.Check (CheckResult (..), CheckStatus (..))
import Support.AppFixtures (draftRequest, purchaseContent)
import Support.Fixtures (assured, lastOf, mkId, why)
import Support.History


spec :: Spec
spec = do
    describe "13.18 FR-DST-011 9.11.7 解決は、選んだ系列の帳簿をそのまま残す" $ do
        it "keeps exactly the chosen branch, whichever of three it is, and the book can be read again" $ do
            (h, fact) <- base
            branches <-
                sequenceA
                    [ stored <$> fork 300 (revising fact) (historyState h)
                    , stored <$> fork 301 (retracting fact) (historyState h)
                    , stored <$> fork 302 (addLeaf "5196") (historyState h)
                    ]
            for_ branches \(kept, events) -> do
                let
                    txs = baseTxs h <> branches
                    alone = foldl' applyEvent (historyState h) events
                resolved <- resolving 310 kept txs
                reread <- readAgain (txs <> [(mergedTx resolved, [])])
                contentsOf reread `shouldBe` contentsOf alone
                contentsOf (mergedState resolved) `shouldBe` contentsOf alone
        it "MG2 does not merge two resolutions that chose opposite branches, and resolves them to either" $ do
            (h, fact) <- base
            a <- stored <$> fork 300 (revising fact) (historyState h)
            b <- stored <$> fork 301 (retracting fact) (historyState h)
            let
                txs = baseTxs h <> [a, b]
            keepsA <- (\r -> (mergedTx r, [])) <$> resolving 310 (fst a) txs
            keepsB <- (\r -> (mergedTx r, [])) <$> resolving 311 (fst b) txs
            let
                both = txs <> [keepsA, keepsB]
            mergeAt (fst keepsA) both
                `shouldBe` Left (BookWideChange (txId (fst keepsA) :| [txId (fst keepsB)]))
            for_ [(keepsA, a), (keepsB, b)] \((resolution, _), (_, events)) -> do
                resolved <- resolving 313 resolution both
                reread <- readAgain (both <> [(mergedTx resolved, [])])
                contentsOf reread `shouldBe` contentsOf (foldl' applyEvent (historyState h) events)
        it "merges two resolutions that chose the same branch" $ do
            (h, fact) <- base
            a <- stored <$> fork 300 (revising fact) (historyState h)
            b <- stored <$> fork 301 (retracting fact) (historyState h)
            let
                txs = baseTxs h <> [a, b]
            first' <- (\r -> (mergedTx r, [])) <$> resolving 310 (fst a) txs
            second <- (\r -> (mergedTx r, [])) <$> resolving 311 (fst a) txs
            merged <- either (fail . show) pure (mergeAt (fst first') (txs <> [first', second]))
            contentsOf (mergedState merged) `shouldBe` contentsOf (foldl' applyEvent (historyState h) (snd a))
        it "MG2 does not merge a record made on the branch that the other side excluded" $ do
            (h, fact) <- base
            a <- stored <$> fork 300 (revising fact) (historyState h)
            excluded <- fork 301 (retracting fact) (historyState h)
            onExcluded <- stored <$> fork 302 (recordOther "除外を知らずに続けた記録") (committedState excluded)
            let
                txs = baseTxs h <> [a, stored excluded]
            resolution <- (\r -> (mergedTx r, [])) <$> resolving 310 (fst a) txs
            mergeAt (fst onExcluded) (txs <> [resolution, onExcluded])
                `shouldBe` Left (BookWideChange (txId (fst resolution) :| []))
        it "merges a resolution with a record that does not rest on the excluded branch" $ do
            (h, fact) <- base
            a <- stored <$> fork 300 (revising fact) (historyState h)
            b <- stored <$> fork 301 (retracting fact) (historyState h)
            other <- stored <$> fork 302 (recordOther "無関係の記録") (historyState h)
            let
                txs = baseTxs h <> [a, b]
            resolution <- (\r -> (mergedTx r, [])) <$> resolving 310 (fst a) txs
            merged <- either (fail . show) pure (mergeAt (fst other) (txs <> [resolution, other]))
            contentsOf (mergedState merged)
                `shouldBe` contentsOf (foldl' applyEvent (historyState h) (snd a <> snd other))

    describe "MB3 9.11.7 解決で外した系列の、権限を取り上げる変更は残る" $ do
        let
            joining = mkId 73 :: PeerId
            another = mkId 74 :: PeerId
            key make n = assured (make (BS.replicate 32 n))
            adding n peer role =
                MembershipEvent
                    ( PeerAdded
                        (mkId (9000 + fromIntegral n))
                        peer
                        (key mkMemberSigningKey n)
                        (key mkMemberExchangeKey n)
                        role
                    )
            -- 二台目の端末を足した帳簿と、そこから分かれた二つの系列
            branching excludedEvents = do
                (h, _) <- base
                added <- following 501 h [adding 21 joining Bookkeeper]
                other <- stored <$> fork 302 (addLeaf "5196") (historyState h)
                let
                    from tx events = ((fst added) {txId = tx, txLink = Follows (mkId 501)}, events)
                    kept = from (mkId 502) (snd other)
                    dropped = from (mkId 503) excludedEvents
                    txs = baseTxs h <> [added, kept, dropped]
                resolved <- resolving 310 (fst kept) txs
                reread <- readAgain (txs <> [(mergedTx resolved, [])])
                bookMembership reread `shouldBe` bookMembership (mergedState resolved)
                alone <- readAgain (baseTxs h <> [added, kept])
                contentsOf reread `shouldBe` contentsOf alone
                pure (bookMembership alone, bookMembership reread)
            following n h events = do
                (header, _) <- lastOf "the base Txs" (baseTxs h)
                pure (header {txId = mkId n, txLink = Follows (txId header)}, events)
        it "keeps the revocation and the renewed key" $ do
            (_, membership) <-
                branching [MembershipEvent (PeerRevoked joining why Nothing), MembershipEvent (DataKeyRotated 2)]
            currentMember joining membership `shouldBe` Nothing
            membershipDataKeyVersion membership `shouldBe` 2
        it "keeps a lowered role" $ do
            (alone, membership) <- branching [MembershipEvent (PeerRoleChanged joining Viewer)]
            (memberRole <$> currentMember joining alone) `shouldBe` Just Bookkeeper
            (memberRole <$> currentMember joining membership) `shouldBe` Just Viewer
        it "does not keep what gives a permission" $ do
            (alone, membership) <-
                branching [MembershipEvent (PeerRoleChanged joining Owner), adding 22 another Owner]
            membership `shouldBe` alone

    describe "MG3 §6.5 統合した帳簿の検証で新しく Error になる" $ do
        it "reports only error findings that neither branch had" $ do
            (h, _) <- base
            drafted <- fork 300 (\e s -> createDraftJournal e s draftRequest) (historyState h)
            -- 下書きの仕訳は CHK-JNL-01（Error）。一方の系列に既にあるなら、統合で新しく生じたものではない
            newErrors [historyState h, committedState drafted] (committedState drafted) `shouldBe` []
            newErrors [historyState h] (committedState drafted)
                `shouldSatisfy` any \r -> checkId r == "CHK-JNL-01" && checkStatus r == Error
        it "accepts the merge of a branch that already had an error finding" $ do
            (h, _) <- base
            drafted <- fork 300 (\e s -> createDraftJournal e s draftRequest) (historyState h)
            other <- fork 301 (recordOther "B") (historyState h)
            mergeAt (committedTx other) (baseTxs h <> [stored drafted, stored other])
                `shouldSatisfy` either (const False) (const True)

        it "MG13 FR-MGT-004 refuses to merge a reversed accrual with its posted reversing entry" $ do
            (h, _) <- base
            let
                accrual = draftRequest {cjDate = fromGregorian 2027 1 31, cjReverseOn = Just ReverseNextPeriod}
                post seed entry state =
                    fork seed (\e s -> postJournal e s (PostJournalRequest entry [] Nothing)) state
            drafted <- fork 300 (\e s -> createDraftJournal e s accrual) (historyState h)
            let
                original = responseDraftEntry (committedResponse drafted)
            posted <- post 301 original (committedState drafted)
            takedown <-
                fork 302 (\e s -> draftReversal e s (DraftReversalRequest original)) (committedState posted)
            settled <- post 303 (responseReversalEntry (committedResponse takedown)) (committedState takedown)
            undone <-
                fork
                    304
                    (\e s -> reverseJournal e s (ReverseJournalRequest original (fromGregorian 2027 2 1) "誤り" False))
                    (committedState takedown)
            let
                common = baseTxs h <> [stored drafted, stored posted, stored takedown]
            mergeAt (committedTx settled) (common <> [stored settled, stored undone])
                `shouldSatisfy` rejectedWith \case
                    MergedBookInvalid errors -> map checkId (toList errors) == ["CHK-INT-07"]
                    _ -> False

    describe "AC-086 競合の確認と解決 Tx" $ do
        it "reports the conflict and resolves by excluding the other branch without deleting it" $ do
            (h, fact) <- base
            local <-
                fork
                    300
                    ( \e s ->
                        reviseFact
                            e
                            s
                            (ReviseFactRequest Nothing fact CorrectsRecord purchaseContent {fcAmount = 1} "金額の誤り")
                    )
                    (historyState h)
            incoming <-
                fork 301 (\e s -> retractFact e s (RetractFactRequest Nothing fact "二重登録")) (historyState h)
            let
                txs = baseTxs h <> [stored local, stored incoming]
            conflictReport txs `shouldSatisfy` either (const False) (not . null . conflictKinds)
            case resolveBranches (stampOf 302) (txId (committedTx local)) "金額の訂正を残す" txs of
                Left e -> expectationFailure (show e)
                Right resolved -> do
                    txLink (mergedTx resolved) `shouldSatisfy` \case
                        Resolves _ _ excluded reason -> excluded == [txId (committedTx incoming)] && reason == "金額の訂正を残す"
                        _ -> False
                    bookFacts (mergedState resolved) `shouldBe` bookFacts (committedState local)
                    linearize (map fst txs <> [mergedTx resolved])
                        `shouldSatisfy` either (const False) ((== [txId (mergedTx resolved)]) . toList . lineageTips)
        it "FR-DST-008 reports the trial-balance difference between branches" $ do
            (h, _) <- base
            drafted <- fork 300 (\e s -> createDraftJournal e s draftRequest) (historyState h)
            posted <-
                fork
                    301
                    ( \e s -> postJournal e s (PostJournalRequest (responseDraftEntry (committedResponse drafted)) [] Nothing)
                    )
                    (committedState drafted)
            other <- fork 302 (recordOther "B") (historyState h)
            let
                txs = baseTxs h <> [stored drafted, stored posted, stored other]
            case conflictReport txs of
                Left e -> expectationFailure (show e)
                Right report -> do
                    let
                        byCode =
                            [ (diffAccountCode d, sortOn snd (diffBalances d))
                            | d <- conflictTrialBalance report
                            ]
                    byCode
                        `shouldMatchList` [ ("5110", [(txId (committedTx other), 0), (txId (committedTx posted), 3000)])
                                          , ("1011", [(txId (committedTx posted), -3000), (txId (committedTx other), 0)])
                                          ]
        it "rejects resolving an unknown tip or with an empty reason" $ do
            (h, _) <- base
            a <- fork 300 (recordOther "A") (historyState h)
            b <- fork 301 (recordOther "B") (historyState h)
            let
                txs = baseTxs h <> [stored a, stored b]
            resolveBranches (stampOf 302) (txId (committedTx a)) "" txs
                `shouldSatisfy` either (const True) (const False)
