-- | 逆仕訳の予定（設計書 6.24.4、MG11〜MG13）のテスト。
module Domain.Management.ReversalSpec (spec) where

import Data.Either (isRight)
import Data.List.NonEmpty (NonEmpty (..))
import Test.Hspec

import Domain.Book.Account hiding (applyEvent, decide)
import Domain.Ledger.Journal hiding (applyEvent, decide, management, offices)
import Domain.Management
import Domain.Management.Fixture
import Query.ReversalView
import Support.Fixtures
import Support.LedgerFixtures

import Domain.Ledger.Journal qualified as Journal


spec :: Spec
spec = do
    describe "MG11〜MG13 逆仕訳の予定" $ do
        let
            accrual =
                ( draft
                    (day 2027 3 31)
                    "未払費用の見越"
                    [line supplies Debit 30000, line payable Credit 30000]
                ) {
                    diReversal = Just (ReversalPlan (day 2027 4 1))
                    }
            ledgerAccrual =
                givenWith
                    (ctxWithManagement baseState offices stdChart)
                    [CreateDraft (eid 40) accrual, Post (eid 40) []]
            -- 取崩しの下書き（41）を作り、続けて仕訳の操作をした台帳
            withTakedown commands =
                let
                    step ledger c =
                        either
                            (error . show)
                            (foldl' Journal.applyEvent ledger)
                            (Journal.decide (ctxWithManagement baseState offices stdChart) c ledger)
                    takedown =
                        either (error . show) id $
                            draftScheduledReversal (ctxM ledgerAccrual) (eid 41) (eid 40) (day 2027 4 1) baseState
                in
                    (foldl' step (Journal.applyEvent ledgerAccrual takedown) commands, step)

        it "MG12 取崩しの下書きは全明細の貸借を反転し、会計日は reverseOn、確定しない" $ do
            let
                drafted =
                    either
                        (error . show)
                        id
                        ( draftScheduledReversal
                            (ctxM ledgerAccrual)
                            (eid 41)
                            (eid 40)
                            (day 2027 4 1)
                            baseState
                        )
            case drafted of
                JournalDrafted e -> do
                    entryStatus e `shouldBe` Draft
                    accountingDate e `shouldBe` day 2027 4 1
                    origin e `shouldBe` ScheduledReversalOf (eid 40)
                    map (\l -> (lineAccount l, lineSide l)) (journalLines e)
                        `shouldBe` [(supplies, Credit), (payable, Debit)]
                other -> expectationFailure (show other)

        it "MG11 同じ仕訳の取崩しは二重に作らない（下書き・確定のどちらでも）" $ do
            let
                drafted =
                    either
                        (error . show)
                        id
                        ( draftScheduledReversal
                            (ctxM ledgerAccrual)
                            (eid 41)
                            (eid 40)
                            (day 2027 4 1)
                            baseState
                        )
                ledger1 = Journal.applyEvent ledgerAccrual drafted
            draftScheduledReversal (ctxM ledger1) (eid 42) (eid 40) (day 2027 4 2) baseState
                `shouldSatisfy` isLeft'
            let
                journalContext = ctxWithManagement baseState offices stdChart
                step ledger c =
                    either (error . show) (foldl' Journal.applyEvent ledger) (Journal.decide journalContext c ledger)
                confirmed = step ledger1 (Post (eid 41) [])
                reversed = step confirmed (Reverse (eid 41) (eid 43) (day 2027 4 1) why)
            draftScheduledReversal (ctxM confirmed) (eid 42) (eid 40) (day 2027 4 2) baseState
                `shouldSatisfy` isLeft'
            -- 取り消した取崩しは、作り直せる
            draftScheduledReversal (ctxM reversed) (eid 42) (eid 40) (day 2027 4 2) baseState
                `shouldSatisfy` isRight

        it "到来前・予定のない仕訳の取崩しは作らない" $ do
            draftScheduledReversal (ctxM ledgerAccrual) (eid 41) (eid 40) (day 2027 3 31) baseState
                `shouldSatisfy` isLeft'
            draftScheduledReversal (ctxM postedTagged) (eid 41) (eid 1) (day 2027 4 1) baseState
                `shouldSatisfy` isLeft'

        it "MG13 取りやめた予定は取崩しを作らず、状態が Withdrawn になる" $ do
            let
                withdrawn =
                    foldl'
                        applyEvent
                        baseState
                        (reversalWithdrawalsFor ledgerAccrual baseState [eid 40] (reason "取消のため"))
            draftScheduledReversal (ctxM ledgerAccrual) (eid 41) (eid 40) (day 2027 4 1) withdrawn
                `shouldSatisfy` isLeft'
            map rpvStatus (reversalView (day 2027 4 2) withdrawn ledgerAccrual)
                `shouldBe` [ReversalCalledOff (Just (reason "取消のため")) Nothing]

        it "MG12 FR-MGT-004 取崩しの日は、仕訳の日より後でなければならない" $ do
            let
                journalContext = ctxWithManagement baseState offices stdChart
                on d = accrual {diReversal = Just (ReversalPlan d)}
                create d = Journal.decide journalContext (CreateDraft (eid 40) (on d)) emptyLedger
                drafted = foldl' Journal.applyEvent emptyLedger (either (error . show) id (create (day 2027 4 1)))
            create (day 2027 3 31) `shouldBe` Left [ReversalPlanNotAfterEntry (day 2027 3 31) (day 2027 3 31)]
            create (day 2027 4 1) `shouldSatisfy` isRight
            -- 日付を後から動かしても同じ
            Journal.decide journalContext (EditHeader (eid 40) (day 2027 4 1) "見越") drafted
                `shouldBe` Left [ReversalPlanNotAfterEntry (day 2027 4 1) (day 2027 4 1)]
            Journal.decide journalContext (EditHeader (eid 40) (day 2027 3 30) "見越") drafted
                `shouldSatisfy` isRight

        it "MG13 FR-MGT-004 取崩しを確定した仕訳は、取崩しを取り消すまで取り消せない" $ do
            let
                (confirmed, step) = withTakedown [Post (eid 41) []]
                undo i new = Reverse (eid i) (eid new) (day 2027 4 1) why
                refusal = Left [HasScheduledReversal (eid 40) (eid 41)]
                correction = Correct [eid 45] (eid 46) accrual {diOrigin = CorrectionOf (eid 40) why (decisionId 1 :| [])}
                run' = Journal.decide (ctxWithManagement baseState offices stdChart)
            run' (undo 40 44) confirmed `shouldBe` refusal
            run' correction confirmed `shouldSatisfy` \case
                Left errors -> HasScheduledReversal (eid 40) (eid 41) `elem` errors
                Right _ -> False
            run' (undo 40 44) (step confirmed (undo 41 43)) `shouldSatisfy` isRight

        it "MG13 FR-MGT-004 元の仕訳を取り消した後や予定を取りやめた後に、取崩しの下書きは確定できない" $ do
            let
                (drafted, step) = withTakedown []
                reversed = step drafted (Reverse (eid 40) (eid 44) (day 2027 4 1) why)
                withdrawn = foldl' applyEvent baseState (reversalWithdrawalsFor drafted baseState [eid 40] why)
                post state = Journal.decide (ctxWithManagement state offices stdChart) (Post (eid 41) [])
            post baseState drafted `shouldSatisfy` isRight
            post baseState reversed `shouldBe` Left [ScheduledReversalObsolete (eid 40)]
            post withdrawn drafted `shouldBe` Left [ScheduledReversalObsolete (eid 40)]

        it "MG12 FR-MGT-004 金額や日付を変えた取崩しの下書きは確定できない" $ do
            let
                (drafted, step) = withTakedown []
                post = Journal.decide (ctxWithManagement baseState offices stdChart) (Post (eid 41) [])
                smaller =
                    foldl'
                        step
                        drafted
                        [EditLine (eid 41) 1 (line supplies Credit 1), EditLine (eid 41) 2 (line payable Debit 1)]
            post smaller `shouldBe` Left [ScheduledReversalDiffers (eid 40)]
            post (step drafted (EditHeader (eid 41) (day 2027 4 2) "取崩し"))
                `shouldBe` Left [ScheduledReversalDiffers (eid 40)]
            -- 摘要だけなら変えてよい
            post (step drafted (EditHeader (eid 41) (day 2027 4 1) "取崩し")) `shouldSatisfy` isRight

        it "予定の状態と未処理（期首を過ぎて未確定）を示す" $ do
            let
                views = reversalView (day 2027 4 2) baseState ledgerAccrual
                early = reversalView (day 2027 3 31) baseState ledgerAccrual
                (drafted, step) = withTakedown []
                settled ledger = [(rpvStatus v, isUnsettled v) | v <- reversalView (day 2027 4 2) baseState ledger]
            map (\v -> (rpvStatus v, isUnsettled v)) views `shouldBe` [(ReversalDue, True)]
            map (\v -> (rpvStatus v, isUnsettled v)) early `shouldBe` [(ReversalUpcoming, False)]
            -- 下書きのままでは、まだ処理が終わっていない
            settled drafted `shouldBe` [(ReversalDrafted (eid 41), True)]
            settled (step drafted (Post (eid 41) [])) `shouldBe` [(ReversalPosted (eid 41), False)]
            -- 元の仕訳を取り消したのに、下書きが残っている
            settled (step drafted (Reverse (eid 40) (eid 44) (day 2027 4 1) why))
                `shouldBe` [(ReversalCalledOff Nothing (Just (eid 41)), True)]
            unprocessedReversals (day 2027 4 1) baseState ledgerAccrual `shouldBe` [(eid 40, day 2027 4 1)]
            unprocessedReversals (day 2027 3 31) baseState ledgerAccrual `shouldBe` []
            unprocessedReversals (day 2027 4 1) baseState drafted `shouldBe` []

        it "MG13 FR-MGT-004 予定だけを理由とともに取りやめられ、取崩しがあれば先にそれを片付ける" $ do
            let
                withdraw i state ledger = decide (ctxM ledger) (WithdrawReversal i why) state
                (drafted, _) = withTakedown []
            withdraw (eid 40) baseState ledgerAccrual `shouldBe` Right [ReversalWithdrawn (eid 40) why]
            withdraw (eid 40) (applyEvent baseState (ReversalWithdrawn (eid 40) why)) ledgerAccrual
                `shouldBe` Left [ReversalAlreadyWithdrawn (eid 40)]
            withdraw (eid 40) baseState drafted `shouldBe` Left [ReversalAlreadyDrafted (eid 40) (eid 41)]
            withdraw (eid 1) baseState postedTagged `shouldBe` Left [ReversalPlanMissing (eid 1)]
            withdraw (eid 99) baseState ledgerAccrual `shouldBe` Left [ReversalEntryNotFound (eid 99)]
