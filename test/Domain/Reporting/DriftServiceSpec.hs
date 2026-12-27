-- | 確定した報告書と、今の帳簿の金額の違いの点検（設計書 6.12.6、7 章 CHK-RPT-01・02）。
module Domain.Reporting.DriftServiceSpec (spec) where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Data.Time.Calendar (Day, fromGregorian)
import Data.Word (Word64)
import Test.Hspec

import Application.Command.Chart.MoveAccount (moveAccount)
import Application.Command.Chart.RenameAccount (renameAccount)
import Application.Command.Closing.ClosePeriod (closePeriod)
import Application.Command.Env
import Application.Command.Error (AppError (..))
import Application.Command.Journal.ReverseJournal (reverseJournal)
import Application.Command.Reporting.AmendReport (amendReport)
import Application.Command.Reporting.ApproveReport (approveReport)
import Application.Command.Reporting.FinalizeReport (finalizeReport)
import Application.Command.Reporting.IssueReport (issueReport)
import Application.Command.Transaction.RecordTransaction (recordTransaction)
import Application.Port.Chart.MoveAccount
import Application.Port.Chart.RenameAccount (RenameAccountRequest (..))
import Application.Port.Closing.ClosePeriod (ClosePeriodRequest (..))
import Application.Port.Journal.ReverseJournal (ReverseJournalRequest (..))
import Application.Port.Reporting.AmendReport
import Application.Port.Reporting.ApproveReport (ApproveReportRequest (..))
import Application.Port.Reporting.FinalizeReport
import Application.Port.Reporting.IssueReport (IssueReportRequest (..))
import Application.Port.Resolve.Reference (displayReportIn, resolveReport)
import Application.Port.Transaction.RecordTransaction
import Domain.Book
import Domain.Book.Account (Side (..))
import Domain.Closing (ClosingError (..))
import Domain.Policy (Treatment (..))
import Domain.Reporting
    ( Issuance (..)
    , IssueChannel (..)
    , ReportBasis (..)
    , ReportId
    , ReportKind (..)
    )
import Domain.Shared.Check
import Domain.Shared.Ref (EntityRef (..))
import Support.AppFixtures


february :: Day
february = fromGregorian 2027 2 28


finalized
    :: Word64
    -> ReportKind
    -> ReportRangeRequest
    -> Maybe ReportId
    -> BookState
    -> IO (BookState, ReportId)
finalized n kind range replacing state = do
    done <-
        expectCommitted
            ( finalizeReport
                (envOn n)
                state
                ( FinalizeReportRequest
                    kind
                    range
                    PostedOnly
                    Nothing
                    []
                    ((,"数字の直し") . displayReportIn (bookReports state) <$> replacing)
                )
            )
    i <-
        expectResolved
            (resolveReport (bookReports (committedState done)) (responseReport (committedResponse done)))
    pure (committedState done, i)


approvedReport :: Word64 -> ReportId -> BookState -> IO BookState
approvedReport n i state =
    committedState
        <$> expectCommitted
            ( approveReport
                (envOn n)
                state
                (ApproveReportRequest (displayReportIn (bookReports state) i) february)
            )


issuedReport :: Word64 -> ReportId -> BookState -> IO BookState
issuedReport n i state =
    committedState
        <$> expectCommitted
            ( issueReport
                (envOn n)
                state
                ( IssueReportRequest
                    (displayReportIn (bookReports state) i)
                    (Issuance february Submission "取引銀行" Nothing Nothing)
                )
            )


recorded :: Word64 -> RecordTransactionRequest -> BookState -> IO BookState
recorded n request state = committedState <$> expectCommitted (recordTransaction (envOn n) state request)


expense :: RecordTransactionRequest
expense =
    purchase {
        rtLines = simpleLine Debit "5110" 3000 :| [simpleLine Credit "2012" 3000]
        , rtTreatment = Expense
        , rtDescription = "消耗品の購入"
        , rtReason = Just "少額なので費用とする"
        }


-- | 検証の重大度と、挙げた報告書。
listed :: Text -> BookState -> [(CheckStatus, [ReportId])]
listed key state =
    [ ( checkStatus c
      , [i | Finding refs <- checkFindings c, RefReport i <- refs]
      )
    | c <- checkBook emptyCheckInputs state
    , checkId c == key
    ]


spec :: Spec
spec = describe "reports against the current books" do
    it "FR-RPT-018 says nothing applies before any report is finalized" do
        s <- bookCreated
        map (`listed` s) ["CHK-RPT-01", "CHK-RPT-02"]
            `shouldBe` [[(NotApplicable, [])], [(NotApplicable, [])]]
    it "FR-RPT-018 passes while the books still give the same figures, whatever kind of report" do
        s <- recorded 2 expense =<< bookCreated
        (one, _) <- finalized 3 TrialBalance (AsOf february) Nothing s
        (two, _) <- finalized 4 BalanceSheet (AsOf february) Nothing one
        (three, _) <- finalized 5 IncomeStatement (Between (fromGregorian 2027 1 1) february) Nothing two
        listed "CHK-RPT-02" three `shouldBe` [(Passed, [])]
    it "FR-RPT-018 mentions a report that was only finalized, and warns once it is approved or issued" do
        (s, ref) <- finalized 2 TrialBalance (AsOf february) Nothing =<< bookCreated
        later <- recorded 3 purchase s
        listed "CHK-RPT-02" later `shouldBe` [(Info, [ref])]
        listed "CHK-RPT-01" later `shouldBe` [(NotApplicable, [])]
        approved <- approvedReport 4 ref later
        listed "CHK-RPT-01" approved `shouldBe` [(Warning, [ref])]
        listed "CHK-RPT-02" approved `shouldBe` [(NotApplicable, [])]
        issued <- issuedReport 5 ref approved
        listed "CHK-RPT-01" issued `shouldBe` [(Warning, [ref])]
    it "FR-RPT-018 counts an entry on the last day of the report, and not one on the day after" do
        (s, ref) <- finalized 2 TrialBalance (AsOf february) Nothing =<< bookCreated
        onLast <- recorded 3 purchase {rtDate = february} s
        listed "CHK-RPT-02" onLast `shouldBe` [(Info, [ref])]
        dayAfter <- recorded 3 purchase {rtDate = fromGregorian 2027 3 1} s
        listed "CHK-RPT-02" dayAfter `shouldBe` [(Passed, [])]
    it "FR-RPT-018 counts only entries between the first and last day of an income statement" do
        (s, ref) <-
            finalized 2 IncomeStatement (Between (fromGregorian 2027 2 1) february) Nothing =<< bookCreated
        before' <- recorded 3 expense {rtDate = fromGregorian 2027 1 31} s
        listed "CHK-RPT-02" before' `shouldBe` [(Passed, [])]
        onFirst <- recorded 3 expense {rtDate = fromGregorian 2027 2 1} s
        listed "CHK-RPT-02" onFirst `shouldBe` [(Info, [ref])]
    it
        "FR-RPT-018 sees an expense in the profit shown by the balance sheet, but not in an income statement without one"
        do
            (one, sheet) <- finalized 2 BalanceSheet (AsOf february) Nothing =<< bookCreated
            (two, income) <- finalized 3 IncomeStatement (Between (fromGregorian 2027 1 1) february) Nothing one
            bought <- recorded 4 purchase two
            listed "CHK-RPT-02" bought `shouldBe` [(Info, [sheet])]
            spent <- recorded 4 expense two
            listed "CHK-RPT-02" spent `shouldBe` [(Info, [sheet, income])]
    it
        "FR-RPT-018 compares the debit and credit totals of a trial balance even when the balances agree again"
        do
            (one, trial) <- finalized 2 TrialBalance (AsOf february) Nothing =<< bookCreated
            (two, _) <- finalized 3 BalanceSheet (AsOf february) Nothing one
            done <- expectCommitted (recordTransaction (envOn 4) two purchase)
            back <-
                expectCommitted
                    ( reverseJournal
                        (envOn 5)
                        (committedState done)
                        (ReverseJournalRequest (responseEntry (committedResponse done)) february "二重に記録した" False)
                    )
            listed "CHK-RPT-02" (committedState back) `shouldBe` [(Info, [trial])]
    it "FR-RPT-018 says nothing when an account is only renamed or moved under another heading" do
        s <- recorded 2 expense =<< bookCreated
        (one, _) <- finalized 3 TrialBalance (AsOf february) Nothing s
        moved <- expectCommitted (moveAccount (envOn 4) one (MoveAccountRequest "5110" "53" "表示区分の見直し"))
        renamed <-
            expectCommitted
                (renameAccount (envOn 5) (committedState moved) (RenameAccountRequest "5110" "5197" "事務用品" "名称の整理"))
        listed "CHK-RPT-02" (committedState renamed) `shouldBe` [(Passed, [])]
    it "FR-RPT-022 leaves out a replaced report and compares the one that replaced it" do
        (one, old) <- finalized 2 TrialBalance (AsOf february) Nothing =<< bookCreated
        two <- recorded 3 purchase one
        (three, new) <- finalized 4 TrialBalance (AsOf february) (Just old) two
        listed "CHK-RPT-02" three `shouldBe` [(Passed, [])]
        again <- recorded 5 expense three
        listed "CHK-RPT-02" again `shouldBe` [(Info, [new])]
    it "FR-RPT-025 leaves out an issued report with an amended edition, and the amended edition itself" do
        (one, ref) <- finalized 2 TrialBalance (AsOf february) Nothing =<< bookCreated
        issued <- issuedReport 4 ref =<< approvedReport 3 ref one
        later <- recorded 5 purchase issued
        listed "CHK-RPT-01" later `shouldBe` [(Warning, [ref])]
        amended <-
            expectCommitted
                ( amendReport
                    (envOn 6)
                    later
                    (AmendReportRequest (displayReportIn (bookReports later) ref) (ReclassifyBecause "表示の見直し") Nothing [])
                )
        map (`listed` committedState amended) ["CHK-RPT-01", "CHK-RPT-02"]
            `shouldBe` [[(NotApplicable, [])], [(NotApplicable, [])]]
    it "FR-CLS-003 asks a close to acknowledge an approved report, but not one that was only finalized" do
        (s, ref) <- finalized 2 TrialBalance (AsOf (fromGregorian 2027 1 31)) Nothing =<< bookCreated
        later <- recorded 3 purchase {rtDate = fromGregorian 2027 1 20} s
        let
            asked state = case closePeriod (envOn 9) state (ClosePeriodRequest "2027-01" [] emptyCheckInputs) of
                Left (Rejected [BookClosingError (Unacknowledged checks)]) -> filter (`elem` ["CHK-RPT-01", "CHK-RPT-02"]) (map checkId checks)
                other -> ["not asked: " <> either (const "refused") (const "closed") other]
        asked later `shouldBe` []
        approved <- approvedReport 4 ref later
        asked approved `shouldBe` ["CHK-RPT-01"]
    it "FR-CLS-003 does not ask about an approved income statement that starts after the closed month" do
        (s, ref) <-
            finalized 2 IncomeStatement (Between (fromGregorian 2027 2 1) february) Nothing =<< bookCreated
        approved <- approvedReport 4 ref =<< recorded 3 expense s
        listed "CHK-RPT-01" approved `shouldBe` [(Warning, [ref])]
        case closePeriod (envOn 9) approved (ClosePeriodRequest "2027-01" [] emptyCheckInputs) of
            Left (Rejected [BookClosingError (Unacknowledged checks)]) -> map checkId checks `shouldNotContain` ["CHK-RPT-01"]
            _ -> expectationFailure "the close was not asked to acknowledge anything"
    it "FR-CLS-003 does not ask again when a later month is closed" do
        (s, ref) <- finalized 2 TrialBalance (AsOf (fromGregorian 2027 1 31)) Nothing =<< bookCreated
        approved <- approvedReport 4 ref =<< recorded 3 purchase {rtDate = fromGregorian 2027 1 20} s
        closed <-
            closedWithAcks
                (\acks -> closePeriod (envOn 5) approved (ClosePeriodRequest "2027-01" acks emptyCheckInputs))
        listed "CHK-RPT-01" (committedState closed) `shouldBe` [(Warning, [ref])]
        case closePeriod (envOn 9) (committedState closed) (ClosePeriodRequest "2027-02" [] emptyCheckInputs) of
            Left (Rejected [BookClosingError (Unacknowledged checks)]) -> map checkId checks `shouldNotContain` ["CHK-RPT-01"]
            _ -> expectationFailure "the close was not asked to acknowledge anything"
