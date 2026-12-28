module Query.DeadlineViewSpec (spec) where

import Data.Time.Calendar (Day)
import Test.Hspec

import Domain.Book.State (BookState, emptyBookState)
import Domain.Contract hiding (decide)
import Domain.Deadline
import Domain.Event (DomainEvent (..))
import Domain.Taxpayer
    ( Jurisdiction (JP)
    , PeriodProfile (..)
    , TaxpayerEvent (..)
    , TaxpayerInput (..)
    )
import Query.DeadlineView
import Support.ContractContext (openContext)
import Support.Fixtures
import Support.TaxpayerFixtures (individualProfile, privateProfile)

import Domain.Book.State qualified as BookState
import Domain.Contract qualified as Contract


-- | 完了記録を付けた期限だけ。
upcomingDeadlines :: Day -> Day -> BookState -> [Deadline]
upcomingDeadlines from end state = [deadline | DueDeadline deadline <- viewDueItems (deadlineView from from end state)]


spec :: Spec
spec = do
    describe "FR-DLN-003 期限の一覧" $ do
        it "空の帳簿では期限がない" $
            upcomingDeadlines (day 2026 1 1) (day 2027 12 31) emptyBookState `shouldBe` []
        it "契約イベントを反映した帳簿から支払予定を導出する" $ do
            let
                input =
                    ContractInput {
                        contractTitle = "クラウド利用料"
                        , contractKind = SubscriptionContract
                        , contractCounterparty = Nothing
                        , contractStartsOn = day 2026 4 1
                        , contractEndsOn = Nothing
                        , contractRenewal = ManualRenewal
                        , contractNoticeDays = 30
                        , contractPayment = Just (PaymentTerms (yen 3000) (BillingCycle 1) (day 2026 4 15))
                        , contractNote = Nothing
                        }
                events =
                    either (const []) id $
                        Contract.decide
                            openContext
                            (RegisterContract (mkId 1) input)
                            emptyContracts
                state = foldl' BookState.applyEvent emptyBookState (map ContractEvent events)
                result = upcomingDeadlines (day 2026 4 1) (day 2026 6 30) state
            length events `shouldBe` 1
            map deadlineDueOn result `shouldBe` [day 2026 4 15, day 2026 5 15, day 2026 6 15]
            map deadlineAmount result `shouldBe` [Just (yen 3000), Just (yen 3000), Just (yen 3000)]
        it
            "FR-TXP-006 says for which periods no tax deadline is shown because the taxpayer is not in business"
            $ do
                private <- privateProfile 2026
                business <- individualProfile 2027
                let
                    state =
                        foldl'
                            BookState.applyEvent
                            emptyBookState
                            ( TaxpayerEvent (TaxpayerRegistered (mkId 1) (TaxpayerInput "山田太郎" Nothing JP))
                                : map (TaxpayerEvent . PeriodProfileRecorded) [private, business]
                            )
                    unjudged from end = viewUnjudgedPeriods (deadlineView from from end state)
                unjudged (day 2026 1 1) (day 2026 12 31) `shouldBe` [profilePeriod private]
                unjudged (day 2027 12 31) (day 2028 12 31) `shouldBe` [profilePeriod private]
                unjudged (day 2028 1 1) (day 2028 12 31) `shouldBe` []
                unjudged (day 2025 1 1) (day 2025 12 31) `shouldBe` []
