-- | 定期取引を止めた日以後の回から確定した仕訳の点検（設計書 7 章 CHK-RCR-01）。
module Domain.Book.StoppedRecurringSpec (spec) where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Time.Calendar (Day)
import Test.Hspec

import Domain.Book
import Domain.Management
    ( DayOfMonth (..)
    , ManagementCommand (..)
    , RecurringInput (..)
    , Schedule (..)
    )
import Domain.Management.Tags (Occurrence (..), RecurringId)
import Domain.Master.JournalTemplate (TemplateLine (..))
import Domain.Shared.Check
import Domain.Shared.DateRange (mkDateRange)
import Domain.Shared.Ref (EntityRef (..))
import Support.Fixtures
import Support.LedgerFixtures (draft, eid, line)
import Support.RecordedBook

import Domain.Book.Account qualified as A
import Domain.Event qualified as E
import Domain.Ledger.Journal qualified as J


rent :: RecurringId
rent = mkId 970


registering :: (A.AccountCode -> A.AccountId) -> BookCommand
registering accountOf =
    WriteManagement
        ( RegisterRecurring
            rent
            RecurringInput {
                riDescription = "家賃"
                , riTemplate =
                    Right
                        ( TemplateLine (accountOf "1012") Nothing Nothing A.Credit (Just (pos 1000))
                            :| [TemplateLine (accountOf "4001") Nothing Nothing A.Debit (Just (pos 1000))]
                        )
                , riSchedule = Monthly (MonthDay 25)
                , riAmounts = []
                , riStartsOn = day 2027 1 1
                , riEndsOn = Nothing
                , riContract = Nothing
                }
        )


drafting, posting :: Int -> Day -> [BookCommand]
drafting n on = [DraftRecurrence (eid n) (Occurrence rent on) []]
posting n on = drafting n on <> [WriteJournal (J.Post (eid n) [])]


stopping :: Day -> BookCommand
stopping on = WriteManagement (StopRecurring rent on why)


listedIn :: BookState -> [(CheckStatus, [Finding])]
listedIn state =
    [ (checkStatus c, checkFindings c) | c <- checkBook emptyCheckInputs state, checkId c == "CHK-RCR-01"
    ]


listed :: [BookCommand] -> IO [(CheckStatus, [Finding])]
listed commands = listedIn <$> recorded (\accountOf -> registering accountOf : commands)


entries :: [Int] -> [Finding]
entries = map (Finding . pure . RefJournal . eid)


july :: Day
july = day 2027 7 25


spec :: Spec
spec = describe "CHK-RCR-01 MG10 FR-MGT-003 止めた定期取引の、止めた日以後の回" do
    it "lists only the occurrences on or after the day it stopped" $
        listed
            (posting 1 (day 2027 6 25) <> posting 2 july <> posting 3 (day 2027 8 25) <> [stopping july])
            `shouldReturn` [(Warning, entries [2, 3])]
    it "does not list an occurrence the day before it stopped" $
        listed (posting 1 july <> [stopping (day 2027 7 26)]) `shouldReturn` [(Passed, [])]
    it "passes while the recurring transaction goes on" $
        listed (posting 1 july) `shouldReturn` [(Passed, [])]
    it "does not apply to a draft, nor to an entry that was reversed" do
        listed (drafting 1 july <> [stopping july]) `shouldReturn` [(NotApplicable, [])]
        listed
            (posting 1 july <> [stopping july, WriteJournal (J.Reverse (eid 1) (eid 2) july why)])
            `shouldReturn` [(NotApplicable, [])]
    it "points to the entry that corrected the original" do
        state <-
            recorded \accountOf ->
                registering accountOf
                    : posting 1 july <> [stopping july, WriteJournal (J.Reverse (eid 1) (eid 2) july why)]
        original <- expectJust "original" (J.findEntry (eid 1) (bookLedger state))
        corrected <-
            expectRight
                "entry"
                ( J.createAmendment
                    (eid 3)
                    (draft july "家賃" [line (J.lineAccount l) (J.lineSide l) 900 | l <- J.journalLines original]) {
                        J.diOrigin = J.CorrectionOf (eid 1) why (mkId 980 :| [])
                        }
                )
        listedIn
            ( foldl'
                applyEvent
                state
                (map E.JournalEvent [J.JournalDrafted corrected, J.JournalPosted (eid 3) mempty])
            )
            `shouldBe` [(Warning, entries [3])]
    it "looks only at the entries of the period being closed" do
        state <- recorded (\accountOf -> registering accountOf : posting 1 july <> [stopping july])
        august <- expectJust "range" (mkDateRange (day 2027 8 1) (day 2027 8 31))
        [checkStatus c | c <- readiness emptyCheckInputs august state, checkId c == "CHK-RCR-01"]
            `shouldBe` [NotApplicable]
