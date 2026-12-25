-- | 定期取引の画面に並べる回の選び方（設計書 6.24.3・6.24.10、FR-MGT-003）。
module Query.RecurringViewSpec (spec) where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Data.Time.Calendar (Day)
import Test.Hspec

import Data.Text qualified as T

import Domain.Book (BookState)
import Domain.Book.Account (AccountId, AccountType (..), Side (..))
import Domain.Event (DomainEvent (..))
import Domain.Management
import Domain.Management.Tags (Occurrence (..), RecurringId)
import Domain.Master.JournalTemplate (TemplateLine (..))
import Domain.Shared.Money (Positive)
import Interface.Catalog.Language (Language (..))
import Interface.Controller.Management.Budget (ManagementTab (..), defaultSelection)
import Interface.Presenter.Management.Budget (ManagementScreen (..), presentManagement)
import Query.ManagementView (managementOccurrences)
import Query.RecurringView
import Support.Fixtures (day, mkId, pos, why)
import Support.ManagementFixtures


rentAccount, cash :: AccountId
rentAccount = mkId 723002
cash = mkId 723003


rent, power :: RecurringId
rent = mkId 724001
power = mkId 724002


registered :: RecurringId -> Text -> DayOfMonth -> Day -> Maybe Positive -> DomainEvent
registered i name on from amount =
    ManagementEvent . RecurringRegistered i $
        RecurringInput {
            riDescription = name
            , riTemplate =
                Right
                    ( TemplateLine rentAccount Nothing Nothing Debit amount
                        :| [TemplateLine cash Nothing Nothing Credit amount]
                    )
            , riSchedule = Monthly on
            , riAmounts = []
            , riStartsOn = from
            , riEndsOn = Nothing
            , riContract = Nothing
            }


book :: [DomainEvent] -> BookState
book extra =
    stateOf $
        accountEvents 723002 "5113" "地代家賃" Expense False
            <> accountEvents 723003 "1011" "現金" Asset False
            <> [ registered rent "家賃" EndOfMonth (day 2027 1 1) (Just (pos 100000))
               , registered power "電気代" (MonthDay 20) (day 2027 2 1) Nothing
               ]
            <> extra


screen :: BookState -> ManagementScreen
screen = presentManagement Japanese (day 2027 2 28) RecurringTab' defaultSelection (const Nothing)


spec :: Spec
spec = describe "6.24.10 定期取引のタブ" do
    it "FR-MGT-003 処理していない回と、定期取引ごとの次の回だけを、発生日の順に並べる" do
        map rovOccurrence (managementOccurrences (day 2027 2 28) (book []))
            `shouldBe` [ Occurrence rent (day 2027 1 31)
                       , Occurrence power (day 2027 2 20)
                       , Occurrence rent (day 2027 2 28)
                       , Occurrence power (day 2027 3 20)
                       , Occurrence rent (day 2027 3 31)
                       ]
    it "MG10 FR-MGT-003 止めた定期取引は、止める前の回だけを並べる" do
        map
            rovOccurrence
            ( managementOccurrences
                (day 2027 2 28)
                (book [ManagementEvent (RecurringStopped rent (day 2027 2 1) why)])
            )
            `shouldBe` [ Occurrence rent (day 2027 1 31)
                       , Occurrence power (day 2027 2 20)
                       , Occurrence power (day 2027 3 20)
                       ]
    it "FR-MGT-003 行に金額と状態を、詳細に周期と、額の決まらない回の下書きの作り方を示す" do
        let
            shown = screen (book [])
        map (take 4) (take 2 (msRows shown))
            `shouldBe` [["家賃", "2027-01-31", "100,000", "未処理"], ["電気代", "2027-02-20", "毎回違う", "未処理"]]
        map (T.isInfixOf "--amount" . T.unlines) (take 3 (msDetails shown)) `shouldBe` [False, True, False]
        msEmpty shown `shouldBe` Nothing
        length (msDetails shown) `shouldBe` length (msRows shown)
        [name | (name, True) <- msTabs shown] `shouldBe` ["定期取引"]
    it "FR-MGT-003 登録がなければ、登録のしかたを示す" do
        msRows (screen (stateOf [])) `shouldBe` []
        msEmpty (screen (stateOf [])) `shouldSatisfy` maybe False (T.isInfixOf "owl recurring add")
