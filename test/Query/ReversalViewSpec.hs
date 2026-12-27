-- | 期首の取崩しの画面に並べる予定の選び方（設計書 6.24.4・6.24.10、FR-MGT-004）。
module Query.ReversalViewSpec (spec) where

import Data.Time.Calendar (Day)
import Test.Hspec

import Data.Text qualified as T

import Domain.Book (BookState)
import Domain.Book.Account (AccountType (..), Side (..))
import Domain.Event (DomainEvent (..))
import Domain.Ledger.JournalEntry
import Domain.Management (ManagementEvent (ReversalWithdrawn))
import Domain.Management.Tags (emptyLineTags)
import Interface.Catalog.Language (Language (..))
import Interface.Controller.Management.Budget (ManagementTab (..), defaultSelection)
import Interface.Presenter.Management.Budget (ManagementScreen (..), presentManagement)
import Query.ManagementView (managementReversals)
import Query.ReversalView
import Support.Fixtures (day, mkId, pos, why)
import Support.LedgerFixtures (eid)
import Support.ManagementFixtures


entry :: Int -> Day -> Maybe Day -> Origin -> Side -> Bool -> [DomainEvent]
entry n on reverseDay source side post =
    [ JournalEvent (JournalDrafted e)
    | Right e <-
        [ createDraftEntry
            (eid n)
            DraftInput {
                diKind = Regular
                , diDate = on
                , diDescription = "電気代の見越"
                , diLines =
                    [ lineOf (mkId 725001) side
                    , lineOf (mkId 725002) (if side == Debit then Credit else Debit)
                    ]
                , diOrigin = source
                , diPostingKey = Nothing
                , diReversal = ReversalPlan <$> reverseDay
                }
        ]
    ]
        <> [JournalEvent (JournalPosted (eid n) mempty) | post]
    where
        lineOf account s = LineInput account Nothing s (pos 30000) Nothing Nothing Nothing Nothing emptyLineTags


accrual :: Int -> Day -> Day -> [DomainEvent]
accrual n on reverseDay = entry n on (Just reverseDay) (Manual why) Debit True


book :: [DomainEvent] -> BookState
book extra =
    stateOf $
        accountEvents 725001 "5111" "水道光熱費" Expense False
            <> accountEvents 725002 "2012" "未払費用" Liability False
            <> accrual 1 (day 2027 3 31) (day 2027 4 1)
            <> accrual 2 (day 2027 4 30) (day 2027 5 1)
            <> accrual 3 (day 2027 1 31) (day 2027 2 1)
            <> entry 4 (day 2027 2 1) Nothing (ScheduledReversalOf (eid 3)) Credit True
            <> extra


screen :: BookState -> ManagementScreen
screen = presentManagement Japanese (day 2027 4 1) ReversalTab' defaultSelection (const Nothing)


spec :: Spec
spec = describe "6.24.10 期首の取崩しのタブ" do
    it "FR-MGT-004 処理を待っている取崩しと、これからの取崩しだけを、日付の順に並べる" do
        [(entryId (rpvEntry v), rpvStatus v) | v <- managementReversals (day 2027 4 1) (book [])]
            `shouldBe` [(eid 1, ReversalDue), (eid 2, ReversalUpcoming)]
    it "MG13 FR-MGT-004 取りやめた予定は消え、取崩しの下書きが残っていれば片付け方を示す" do
        let
            withdrawn = ManagementEvent (ReversalWithdrawn (eid 1) why)
            draft = entry 5 (day 2027 4 1) Nothing (ScheduledReversalOf (eid 1)) Credit False
            left = screen (book (draft <> [withdrawn]))
        length (msRows (screen (book [withdrawn]))) `shouldBe` 1
        map (take 1 . drop 4) (msRows left) `shouldBe` [["取りやめ"], ["これから"]]
        map (T.isInfixOf "owl journal discard" . T.unlines) (msDetails left) `shouldBe` [True, False]
    it "FR-MGT-004 行に取崩しの日・摘要・金額・状態を示す" do
        let
            shown = screen (book [])
        [[on, what, amount, status] | on : _ : what : amount : status : _ <- msRows shown]
            `shouldBe` [ ["2027-04-01", "電気代の見越", "30,000", "未処理"]
                       , ["2027-05-01", "電気代の見越", "30,000", "これから"]
                       ]
        [name | (name, True) <- msTabs shown] `shouldBe` ["期首の取崩し"]
        msEmpty shown `shouldBe` Nothing
    it "FR-MGT-004 予定がなければ、付けかたを示す" do
        msEmpty (screen (stateOf [])) `shouldSatisfy` maybe False (T.isInfixOf "--reverse-on")
