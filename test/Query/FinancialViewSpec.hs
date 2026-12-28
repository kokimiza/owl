-- | 財務レビュー用の読み取りモデル：仕訳帳・試算表・元帳・財務諸表・未処理・監査。
module Query.FinancialViewSpec (spec) where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Time.Calendar (fromGregorian)
import Test.Hspec

import Application.Command.Chart.AddAccount (addAccount)
import Application.Command.Env (Committed (..))
import Application.Command.Evidence.LinkEvidence (linkEvidence)
import Application.Command.Evidence.RegisterEvidence (registerEvidence)
import Application.Command.Journal.ReverseJournal (reverseJournal)
import Application.Command.Transaction.RecordTransaction (recordTransaction)
import Application.Port.Chart.AddAccount (AddAccountRequest (..))
import Application.Port.Evidence.LinkEvidence (LinkEvidenceRequest (..))
import Application.Port.Evidence.RegisterEvidence (RegisterEvidenceResponse (..))
import Application.Port.Journal.ReverseJournal (ReverseJournalRequest (..))
import Application.Port.Resolve.Value (resolveAccount)
import Application.Port.Transaction.RecordTransaction
    ( RecordTransactionRequest (..)
    , RecordTransactionResponse (..)
    )
import Domain.Book (bookChart)
import Domain.Book.Account (Side (..))
import Domain.Management.Tags (LineTax (..), PartyRegistration (RegistrationUnconfirmed))
import Domain.Reporting (ReportBasis (..))
import Domain.Shared.DateRange (mkDateRange)
import Query.FinancialView
import Query.FinancialView.JournalBook (representativeTaxes)
import Support.AppFixtures

import Domain.Policy qualified as Policy


spec :: Spec
spec = describe "financialView" $ do
    it "仕訳帳の行に借方・貸方科目と金額、取引先、状態、証憑の有無を持つ" $ do
        c <- expectCommitted . (\s -> recordTransaction (envOn 2) s purchase) =<< bookCreated
        case journalBook (committedState c) of
            [row] -> do
                map bookLineAccountName (bookDebitLines row) `shouldBe` ["工具器具備品"]
                map bookLineAccountName (bookCreditLines row) `shouldBe` ["未払金"]
                map bookLineAmount (bookDebitLines row) `shouldBe` [100000]
                bookCounterpartyNames row `shouldBe` ["機材商事"]
                bookEvidenceCount row `shouldBe` 0
                bookTotal row `shouldBe` 100000
            rows -> expectationFailure ("expected one row, got " <> show (length rows))
    it "絞り込みは科目名・取引先・摘要に効き、空なら全件を返す" $ do
        c <- expectCommitted . (\s -> recordTransaction (envOn 2) s purchase) =<< bookCreated
        let
            rows = journalBook (committedState c)
        length (filterJournalBook "未払" rows) `shouldBe` 1
        length (filterJournalBook "機材商事" rows) `shouldBe` 1
        filterJournalBook "存在しない" rows `shouldBe` []
        filterJournalBook "" rows `shouldBe` rows
    it "試算表の借方合計と貸方合計が一致し、通常残高側と表示区分を持つ" $ do
        c <- expectCommitted . (\s -> recordTransaction (envOn 2) s purchase) =<< bookCreated
        let
            rows = trialBalance (fromGregorian 2027 12 31) (committedState c)
            payable = [r | r <- rows, balanceCode r == "2012"]
        sum (map balanceDebit rows) `shouldBe` sum (map balanceCredit rows)
        map balanceNormalSide payable `shouldBe` [Credit]
        map balanceAmount payable `shouldBe` [100000]
        map balancePresentation payable `shouldSatisfy` all (/= "")
    it "総勘定元帳は科目ごとの残高推移を持ち、補助元帳は取引先別に集計する" $ do
        c <- expectCommitted . (\s -> recordTransaction (envOn 2) s purchase) =<< bookCreated
        let
            state = committedState c
        map ledgerRunningBalance (generalLedger state) `shouldContain` [100000]
        map subledgerLabel (subledger state) `shouldContain` ["機材商事"]
        -- 残高は、総勘定元帳と同じく科目の通常残高側を正とする
        [subledgerBalance r | r <- subledger state, subledgerAccountCode r == "2012"] `shouldBe` [100000]
    it "FR-RPT-004 期間の仕訳帳と元帳は、期間の両端の日を含み、下書きは求めたときだけ示す" $ do
        c <- expectCommitted . (\s -> recordTransaction (envOn 2) s purchase) =<< bookCreated
        (state, draftEntry) <- drafted
        payable <- expectResolved (resolveAccount (bookChart (committedState c)) "2012")
        let
            posted = committedState c
            days from to = foldMap pure (mkDateRange (fromGregorian 2027 2 from) (fromGregorian 2027 2 to))
            journal basis (from, to) s = [bookEntry r | range <- days from to, r <- journalBookIn range basis s]
            ledger (from, to) = [r | range <- days from to, r <- accountLedgerIn range payable posted]
        map (\span' -> length (journal PostedOnly span' posted)) [(1, 9), (1, 10), (10, 10), (11, 28)]
            `shouldBe` [0, 1, 1, 0]
        map (length . ledger) [(1, 9), (10, 10), (11, 28)] `shouldBe` [0, 1, 0]
        map ledgerAccountCode (ledger (1, 28)) `shouldBe` ["2012"]
        map (\basis -> draftEntry `elem` journal basis (1, 28) state) [PostedOnly, IncludingDrafts]
            `shouldBe` [False, True]
    it "月次ダッシュボードと未処理・監査が導出できる" $ do
        c <- expectCommitted . (\s -> recordTransaction (envOn 2) s purchase) =<< bookCreated
        let
            state = committedState c
            day = fromGregorian 2027 2 28
        dashboardPayables (monthlyDashboard day state) `shouldBe` 100000
        map pendingKind (pendingItems day state) `shouldContain` [PendingEvidence]
        map auditKind (auditRows state) `shouldContain` [AuditPosted]
        length (evidenceCheckRows state) `shouldBe` 0
        map clearingLabel (clearingRows day state) `shouldContain` ["機材商事"]
        managementRows day state `shouldBe` [] -- 資産・負債のみの取引は部門損益に出ない
    it "FR-EVD-004 CHK-EVD-03 取引の事実に付けた証憑は、その仕訳の証憑でもある" $ do
        sc <- scenario
        e <- expectCommitted (registerEvidence (envOn 4) (scState sc) (evidenceRequest 'a'))
        l <-
            expectCommitted
                ( linkEvidence
                    (envOn 5)
                    (committedState e)
                    (LinkEvidenceRequest (scPurchaseFact sc) (responseEvidence (committedResponse e)) Nothing)
                )
        let
            state = committedState l
            missing =
                [ pendingTitle row
                | row <- pendingItems (fromGregorian 2027 2 28) state
                , pendingKind row == PendingEvidence
                ]
        missing `shouldBe` ["未払金の支払"]
        [(bookDescription row, bookEvidenceCount row) | row <- journalBook state]
            `shouldBe` [("機材の購入", 1), ("未払金の支払", 0)]
        [(auditDescription row, auditNeedsReview row) | row <- auditRows state]
            `shouldMatchList` [("機材の購入", False), ("未払金の支払", True)]
    it "FR-EVD-004 取り消した仕訳とその反対仕訳には、証憑を求めない" $ do
        c <- expectCommitted . (\s -> recordTransaction (envOn 2) s purchase) =<< bookCreated
        r <-
            expectCommitted
                ( reverseJournal
                    (envOn 3)
                    (committedState c)
                    (ReverseJournalRequest (responseEntry (committedResponse c)) (fromGregorian 2027 2 20) "二重登録" False)
                )
        [ row
          | row <- pendingItems (fromGregorian 2027 2 28) (committedState r)
          , pendingKind row == PendingEvidence
          ]
            `shouldBe` []
        map auditNeedsReview (auditRows (committedState r)) `shouldBe` [False, False]
    it "足した預金の科目も、現金・預金の残高に入る" $ do
        s <- bookCreated
        a <-
            expectCommitted
                (addAccount (envOn 2) s (AddAccountRequest "1013" "定期預金" "101" True False False True))
        let
            deposit =
                purchase {
                    rtDescription = "定期預金の売上入金"
                    , rtLines = simpleLine Debit "1013" 70000 :| [simpleLine Credit "4001" 70000]
                    , rtTreatment = Policy.Expense
                    }
        c <- expectCommitted (recordTransaction (envOn 3) (committedState a) deposit)
        dashboardCash (monthlyDashboard (fromGregorian 2027 2 28) (committedState c)) `shouldBe` 70000
    it "空の帳簿では各一覧が空で、合計は零になる" $ do
        s <- bookCreated
        journalBook s `shouldBe` []
        journalTotals [] `shouldBe` (0, 0, 0)
        pendingItems (fromGregorian 2027 2 28) s `shouldBe` []
    it "FR-CLR-008 FR-HIS-012 取り消した仕訳とその反対仕訳は、取消の日から未消込に数えない" $ do
        c <- expectCommitted . (\s -> recordTransaction (envOn 2) s purchase) =<< bookCreated
        let
            entry = responseEntry (committedResponse c)
        r <-
            expectCommitted
                ( reverseJournal
                    (envOn 3)
                    (committedState c)
                    (ReverseJournalRequest entry (fromGregorian 2027 3 10) "誤り" False)
                )
        let
            openOn day = map clearingRemaining (openItemRows day (committedState r))
        openOn (fromGregorian 2027 3 9) `shouldBe` [100000]
        openOn (fromGregorian 2027 3 10) `shouldBe` []
    it
        "FR-TAX-001 stands for an entry with every taxable treatment once, or with one treatment that has no rate"
        $ do
            let
                tax treatment = LineTax treatment Nothing (Just True) Nothing RegistrationUnconfirmed
            representativeTaxes (map tax [NotSubjectToTax, StandardRated, ReducedFood, StandardRated])
                `shouldBe` map tax [StandardRated, ReducedFood]
            representativeTaxes (map tax [NonTaxable, NotSubjectToTax]) `shouldBe` [tax NonTaxable]
            representativeTaxes [] `shouldBe` []
