-- | 届いた仕訳の記録（eyrie の設計書 8.4「同じ取引の二重の記帳」「勘定科目の変更」「事実・下書き・証憑の書き換え」）。
module Domain.Book.Step.JournalSpec (spec) where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Time.Calendar (fromGregorian)
import Test.Hspec

import Domain.Book
import Domain.Book.Account (AccountCommand (..), NewAccount (..), Side (..))
import Domain.Book.Step
import Domain.Event
import Domain.Ledger.Journal
    ( DraftInput (..)
    , EntryKind (..)
    , JournalError (..)
    , LineInput (..)
    , Origin (..)
    , PostingKey (..)
    )
import Domain.Management.Tags
    ( Axis (..)
    , AxisRequirement (..)
    , emptyLineTags
    )
import Support.AppFixtures (bookCreated)
import Support.Fixtures
import Support.ManagementFixtures (postedEntryEvents)
import Support.Stepping

import Domain.Ledger.Journal qualified as Journal
import Domain.Master.Counterparty qualified as Counterparty
import Domain.Period.FiscalYear qualified as Period


spec :: Spec
spec = describe "step for journals" $ do
    created <- runIO bookCreated
    let
        base = nothingJudged {judgedBook = created}
        cash = accountOf created "1011"
        owed = accountOf created "2012"
        january = day 2027 1 10
        sale = entryOf january cash owed 1000
        write = decided base
        journal = WriteJournal
        outcome = outcomeIn [] base
        refusedWith problem = \case
            Left (NotAllowed errors) -> BookJournalError problem `elem` errors
            _ -> False
        otherwiseDecided = \case Left (DecidedOtherwise _ _) -> True; _ -> False

    describe "FR-SYN-005 受け取った記録の会計検査" $ do
        it "accepts a balanced entry" $
            put
                base
                ( 1
                , []
                , postedEntryEvents
                    9101
                    january
                    "細工していない仕訳"
                    [(cash, Debit, 100, emptyLineTags), (owed, Credit, 100, emptyLineTags)]
                )
                `shouldSatisfy` \case Right _ -> True; Left _ -> False
        it "refuses an unbalanced entry" $
            put
                base
                ( 1
                , []
                , postedEntryEvents
                    9102
                    january
                    "細工した仕訳"
                    [(cash, Debit, 100, emptyLineTags), (owed, Credit, 90, emptyLineTags)]
                )
                `shouldSatisfy` \case Left _ -> True; Right _ -> False
    describe "転記" $ do
        it "FR-JNL-013 takes two entries that look the same, entered on two devices" $
            outcome (write (posted (mkId 1) sale)) (write (posted (mkId 2) sale)) `shouldBe` Right Together
        it "asks when an account is retired while something is posted to it" $ do
            let
                add =
                    WriteAccount
                        ( AddAccount
                            (mkId 9)
                            (NewAccount "1199" "小口" (Just (parentOf created cash)) Nothing True False False False)
                        )
            withAccount <- expectRight "a new account" (put base (1, [], write [add]))
            outcomeIn
                [1]
                withAccount
                (decided withAccount [WriteAccount (DeactivateAccount (mkId 9) why)])
                (decided withAccount (posted (mkId 1) (entryOf january (mkId 9) owed 1000)))
                `shouldBe` Right Chosen
        it "J13 takes an entry without an assignment that became required beside it" $ do
            outcome
                (write [WriteAccount (SetAxisRequirement cash DepartmentAxis AxisRequired why)])
                (write (posted (mkId 1) sale))
                `shouldBe` Right Together
        it "J13 takes an entry whose subaccount was stopped beside it" $ do
            withSub <-
                expectRight
                    "a subaccount"
                    (put base (1, [], write [WriteAccount (AddSubaccount cash (mkId 8) "01" "金庫")]))
            let
                inSub =
                    sale {
                        diLines = [if liAccount l == cash then l {liSubaccount = Just (mkId 8)} else l | l <- diLines sale]
                        }
            outcomeIn
                [1]
                withSub
                (decided withSub [WriteAccount (DeactivateSubaccount cash (mkId 8) why)])
                (decided withSub (posted (mkId 1) inSub))
                `shouldBe` Right Together
        it "MS4 takes a counterparty that was stopped, but not one that nobody registered" $ do
            let
                party =
                    Counterparty.CounterpartyInput "取引先" Nothing Nothing Nothing Nothing (Counterparty.Customer :| [])
                registered = decided base [WriteCounterparty (Counterparty.RegisterCounterparty (mkId 7) party)]
                known = unjudged registered base
                stopped =
                    unjudged
                        (decided known [WriteCounterparty (Counterparty.DeactivateCounterparty (mkId 7) why)])
                        known
                withParty = sale {diLines = [l {liCounterparty = Just (mkId 7)} | l <- diLines sale]}
                record = decided known (posted (mkId 1) withParty)
            put stopped (1, [], record) `shouldSatisfy` either (const False) (const True)
            put base (1, [], record) `shouldSatisfy` \case Left (NotAllowed _) -> True; _ -> False
        it "J1 refuses an entry that does not balance" $ do
            let
                lopsided = sale {diLines = [l | l <- diLines sale, liAccount l == cash]}
                record =
                    write [journal (Journal.CreateDraft (mkId 1) lopsided)]
                        <> [JournalEvent (Journal.JournalPosted (mkId 1) mempty)]
            put base (1, [], record) `shouldSatisfy` refusedWith NoCreditLine
        it "J5 refuses an entry outside the fiscal years" $ do
            let
                late = sale {diDate = day 2030 1 1}
                record =
                    write [journal (Journal.CreateDraft (mkId 1) late)]
                        <> [JournalEvent (Journal.JournalPosted (mkId 1) mempty)]
            put base (1, [], record) `shouldSatisfy` refusedWith (OutsideFiscalYears (day 2030 1 1))
        it "refuses an entered entry that takes the posting key of something else" $
            put
                base
                ( 1
                , []
                , write [journal (Journal.CreateDraft (mkId 1) sale {diPostingKey = Just (PostingKey "adj:dep:1")})]
                )
                `shouldSatisfy` otherwiseDecided
        it "does not judge yet an entry that comes from a decision" $ do
            let
                fromDecision = sale {diOrigin = FromDecisions (mkId 5 :| [])}
                record =
                    [ JournalEvent (Journal.JournalDrafted e)
                    | Right e <- [Journal.createDraftEntry (mkId 1) fromDecision]
                    ]
            length record `shouldBe` 1
            fmap judgedBook (put base (1, [], record)) `shouldSatisfy` \case Left (NotJudged _) -> True; _ -> False

    describe "期首残高" $ do
        let
            opening = sale {diKind = Opening, diDate = day 2027 1 1, diOrigin = OpeningBalance why}
        it "J11 takes an opening balance and an earlier year added beside it" $
            outcome
                (write (posted (mkId 1) opening))
                (write [WritePeriod (Period.AddFiscalYear (fromGregorian 2026 1 1) (fromGregorian 2026 12 31))])
                `shouldBe` Right Together
        it "J11 asks when there are two opening balances" $
            outcome (write (posted (mkId 1) opening)) (write (posted (mkId 2) opening)) `shouldBe` Right Chosen
        it "J11 refuses an opening balance on another day" $ do
            let
                record =
                    write [journal (Journal.CreateDraft (mkId 1) opening {diDate = january})]
                        <> [JournalEvent (Journal.JournalPosted (mkId 1) mempty)]
            put base (1, [], record) `shouldSatisfy` refusedWith (OpeningNotOnFirstDay january)

    describe "下書き" $ do
        let
            draft = unwrap (put base (1, [], write [journal (Journal.CreateDraft (mkId 1) sale)]))
            onDraft = decided draft . map journal
            header text = Journal.EditHeader (mkId 1) january text
            both = outcomeIn [1] draft
        it "asks when one draft is edited in two ways, even in different places" $ do
            both (onDraft [header "甲"]) (onDraft [header "乙"]) `shouldBe` Right Chosen
            both (onDraft [header "甲"]) (onDraft [Journal.RemoveLine (mkId 1) 2]) `shouldBe` Right Chosen
        it "asks when a draft is edited, posted or discarded beside each other" $ do
            both (onDraft [header "甲"]) (onDraft [Journal.Post (mkId 1) []]) `shouldBe` Right Chosen
            both (onDraft [header "甲"]) (onDraft [Journal.DiscardDraft (mkId 1)]) `shouldBe` Right Chosen
            both (onDraft [Journal.Post (mkId 1) []]) (onDraft [Journal.DiscardDraft (mkId 1)])
                `shouldBe` Right Chosen
        it "takes the same posting or discarding once, but asks about the same edit" $ do
            let
                same command = both (onDraft [command]) (onDraft [command])
            map same [header "甲", Journal.Post (mkId 1) [], Journal.DiscardDraft (mkId 1)]
                `shouldBe` [Right Chosen, Right Together, Right Together]
        it "asks about an equal edit, also when the first one was posted since" $ do
            let
                edit = onDraft [header "甲"]
                edited = unwrap (put draft (2, [1], edit))
                posting = (3, [1, 2], decided edited [journal (Journal.Post (mkId 1) [])])
                again = (4, [1], edit)
            [() | Right _ <- ordersOf edited [[posting, again], [again, posting]]] `shouldBe` []
            put edited posting `shouldSatisfy` taken
        it "takes every kind of edit made on one device" $ do
            let
                extra = diLines sale
                edits =
                    [Journal.AddLine (mkId 1) l | l <- take 1 extra]
                        <> [Journal.EditLine (mkId 1) 1 l {liMemo = Just "メモ"} | l <- take 1 extra]
                        <> [Journal.RemoveLine (mkId 1) 3, header "甲", header "甲"]
            put draft (2, [1], onDraft edits) `shouldSatisfy` either (const False) (const True)
        it "refuses an edit that changes two things at once, or the origin" $ do
            let
                twoChanges =
                    foldl'
                        applyEvent
                        (judgedBook draft)
                        (onDraft [Journal.EditHeader (mkId 1) (day 2027 1 11) "取引", Journal.RemoveLine (mkId 1) 2])
                edited =
                    [ JournalEvent (Journal.JournalDraftEdited e)
                    | Just e <- [Journal.findEntry (mkId 1) (bookLedger twoChanges)]
                    ]
            length edited `shouldBe` 1
            put draft (2, [1], edited) `shouldSatisfy` otherwiseDecided
            let
                other = write [journal (Journal.CreateDraft (mkId 1) sale {diOrigin = Manual (reason "別の理由")})]
                swapped = [JournalEvent (Journal.JournalDraftEdited e) | JournalEvent (Journal.JournalDrafted e) <- other]
            put draft (2, [1], swapped) `shouldSatisfy` otherwiseDecided

    describe "取消と、別の取引の確認" $ do
        let
            twice =
                unwrap
                    (put base (1, [], write (posted (mkId 1) sale <> posted (mkId 3) sale {diDate = day 2027 1 11})))
            same = unwrap (put twice (2, [1], write (posted (mkId 4) sale)))
            both = outcomeIn [1, 2] same
            onSame = decided same . map journal
            back n target = Journal.Reverse target (mkId n) (day 2027 1 20) why
        it "checks both complete reversals in a single record and rejects a truncated second operation" do
            let
                firstReversal = onSame [back 11 (mkId 1)]
                secondReversal = onSame [back 12 (mkId 3)]
                events = firstReversal <> secondReversal
                accepted = put same (3, [1, 2], events)
            fmap judgedBook accepted `shouldBe` Right (foldl' applyEvent (judgedBook same) events)
            put same (3, [1, 2], firstReversal <> take 1 secondReversal)
                `shouldSatisfy` \case
                    Left (DecidedOtherwise rejected _) -> [rejected] == take 1 secondReversal
                    _ -> False
        it "asks when one entry is reversed twice" $
            both (onSame [back 11 (mkId 1)]) (onSame [back 12 (mkId 1)]) `shouldBe` Right Chosen
        it "takes the reversal of one entry beside another entry" $
            both (onSame [back 11 (mkId 1)]) (onSame [back 12 (mkId 3)]) `shouldBe` Right Together
        it "refuses a reversal that is drafted but not posted, or whose amounts differ" $ do
            let
                events = onSame [back 11 (mkId 1)]
            put same (3, [1, 2], take 1 events) `shouldSatisfy` otherwiseDecided
            put same (3, [1, 2], onSame [back 11 (mkId 1)]) `shouldSatisfy` either (const False) (const True)
        it "FR-JNL-013 takes the same confirmation once, and asks when the reasons differ" $ do
            let
                apart r = onSame [Journal.Distinguish [mkId 1, mkId 4] (reason r)]
            both (apart "別の客") (apart "別の客") `shouldBe` Right Together
            both (apart "別の客") (apart "別の便") `shouldBe` Right Chosen
        it "FR-JNL-013 takes a confirmation beside the reversal of one of the two" $
            both (onSame [Journal.Distinguish [mkId 1, mkId 4] why]) (onSame [back 11 (mkId 1)])
                `shouldBe` Right Together
        it "FR-JNL-013 refuses a confirmation of entries that do not look the same" $
            put same (3, [1, 2], [JournalEvent (Journal.EntriesDistinguished (mkId 1) (mkId 3 :| []) why)])
                `shouldSatisfy` refusedWith (NotPossibleDuplicates [mkId 1, mkId 3])
        it "FR-JNL-013 takes the reasons given while posting" $
            put
                twice
                ( 2
                , [1]
                , decided
                    twice
                    [journal (Journal.CreateDraft (mkId 4) sale), journal (Journal.Post (mkId 4) [(mkId 1, why)])]
                )
                `shouldSatisfy` either (const False) (const True)
