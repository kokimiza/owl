-- | 会計日に開いていない拠点・部門に割り当てた明細の点検（設計書 7 章 CHK-MST-05）。
module Domain.Book.ClosedAssignmentSpec (spec) where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Time.Calendar (Day)
import Test.Hspec

import Domain.Book
import Domain.Management (DepartmentInput (..), ManagementCommand (..))
import Domain.Management.Tags (DepartmentId, LineTags (..), emptyLineTags)
import Domain.Shared.Check
import Domain.Shared.Id (LineId (..))
import Domain.Shared.Ref (EntityRef (..))
import Support.Fixtures
import Support.LedgerFixtures (draft, eid, line)
import Support.RecordedBook

import Domain.Event qualified as E
import Domain.Ledger.Journal qualified as J
import Domain.Master.Office qualified as O


branch :: O.OfficeId
branch = mkId 901


salesTeam :: DepartmentId
salesTeam = mkId 902


opening :: [BookCommand]
opening =
    [ WriteOffice
        ( O.RegisterOffice
            branch
            (O.OfficeInput "支店" (O.OfficeAddress Nothing ("大阪府大阪市北区梅田1-1" :| [])) (day 2027 1 1))
        )
    , WriteManagement (RegisterDepartment salesTeam (DepartmentInput "10" "営業" (day 2027 1 1)))
    ]


closeBranch, closeSales :: Day -> BookCommand
closeBranch on = WriteOffice (O.CloseOffice branch on Nothing why)
closeSales on = WriteManagement (CloseDepartment salesTeam on why)


atBranch, bySales :: LineTags
atBranch = emptyLineTags {tagOffice = Just branch}
bySales = emptyLineTags {tagDepartment = Just salesTeam}


listed :: BookState -> [(CheckStatus, [Finding])]
listed state =
    [ (checkStatus c, checkFindings c) | c <- checkBook emptyCheckInputs state, checkId c == "CHK-MST-05"
    ]


-- | 2 月 10 日の売上を割り当てて記帳した後の操作。
after' :: LineTags -> [BookCommand] -> IO BookState
after' tags commands =
    recorded \accountOf ->
        opening <> sale 1 (day 2027 2 10) (\l -> l {J.liTags = tags}) accountOf <> commands


spec :: Spec
spec = describe "CHK-MST-05 MG3 MG7 開いていない拠点・部門に割り当てた明細" do
    it "lists a line dated after its office was closed" do
        state <- after' atBranch [closeBranch (day 2027 2 9)]
        listed state `shouldBe` [(Warning, [Finding [RefLine (LineId (eid 1) 1), RefOffice branch]])]
    it "lists a line dated after its department was closed" do
        state <- after' bySales [closeSales (day 2027 2 9)]
        listed state `shouldBe` [(Warning, [Finding [RefLine (LineId (eid 1) 1)]])]
    it "does not list a line dated on the last day" do
        office <- after' atBranch [closeBranch (day 2027 2 10)]
        listed office `shouldBe` [(Passed, [])]
        department <- after' bySales [closeSales (day 2027 2 10)]
        listed department `shouldBe` [(Passed, [])]
    it "does not list the entry that takes back an earlier one after the office was closed" do
        state <- after' atBranch [closeBranch (day 2027 2 15)]
        original <- expectJust "original" (J.findEntry (eid 1) (bookLedger state))
        let
            tagged l = (line (J.lineAccount l) (J.lineSide l) 1000) {J.liTags = J.lineTags l}
        takingBack <-
            expectRight
                "entry"
                ( J.createDraftEntry
                    (eid 2)
                    (draft (day 2027 3 1) "取崩し" (map tagged (J.journalLines original))) {
                        J.diOrigin = J.ScheduledReversalOf (eid 1)
                        }
                )
        listed
            ( foldl'
                applyEvent
                state
                (map E.JournalEvent [J.JournalDrafted takingBack, J.JournalPosted (eid 2) mempty])
            )
            `shouldBe` [(Passed, [])]
    it "disappears once the line is reassigned, or the entry is reversed" do
        moved <-
            after'
                atBranch
                [ closeBranch (day 2027 2 9)
                , WriteManagement (ReassignLineTags (eid 1) 1 emptyLineTags {tagOffice = Just headOffice} why)
                ]
        listed moved `shouldBe` [(Passed, [])]
        reversed <-
            after'
                atBranch
                [closeBranch (day 2027 2 9), WriteJournal (J.Reverse (eid 1) (eid 2) (day 2027 2 10) why)]
        listed reversed `shouldBe` [(NotApplicable, [])]
