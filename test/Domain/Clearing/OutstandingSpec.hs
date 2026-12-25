-- | ある会計日の時点の未消込明細（設計書 6.9.1、FR-OPN-001、FR-HIS-012）。
module Domain.Clearing.OutstandingSpec (spec) where

import Data.List (sortOn)
import Data.Time.Calendar (Day, fromGregorian)
import Test.Hspec

import Domain.Book.Account (AccountId, AccountType (..), Side (..))
import Domain.Book.State (BookState, bookChart, bookClearing, bookLedger)
import Domain.Clearing
import Domain.Event (DomainEvent (..))
import Domain.Management.Tags (emptyLineTags)
import Domain.Shared.Id (LineId (..))
import Support.Fixtures (mkId, why)
import Support.ManagementFixtures


cash, receivable, sales :: AccountId
cash = mkId 1
receivable = mkId 2
sales = mkId 3


march :: Int -> Day
march = fromGregorian 2026 3


-- | 3/1 に 1,000 の売掛金、3/10 に 700 の入金。3/10 に 300、3/20 に 400 を消し込む。
settledTwice :: [DomainEvent]
settledTwice =
    accountEvents 1 "1011" "現金" Asset False
        <> accountEvents 2 "1021" "売掛金" Asset True
        <> accountEvents 3 "4001" "売上高" Income False
        <> entry 10 (march 1) [(receivable, Debit, 1000), (sales, Credit, 1000)]
        <> entry 11 (march 10) [(cash, Debit, 700), (receivable, Credit, 700)]
        <> [ clearingEvent 20 receivable (march 10) [(10, 1, 11, 2, 300)]
           , clearingEvent 21 receivable (march 20) [(10, 1, 11, 2, 400)]
           ]
    where
        entry n day ls =
            postedEntryEventsDetailed
                n
                day
                "取引"
                [(a, s, amount, emptyLineTags, Nothing, Nothing) | (a, s, amount) <- ls]


-- | 明細・種類・残り・最後の消込日。
on :: Day -> BookState -> [(LineId, OpenItemKind, Integer, Maybe Day)]
on day state =
    sortOn
        (\(l, _, _, _) -> l)
        [ (outstandingLine o, outstandingKind o, outstandingRemaining o, outstandingLastSettledOn o)
        | o <- outstandingOn (bookChart state) (bookLedger state) (bookClearing state) day
        ]


sale, receipt :: LineId
sale = LineId (mkId 10) 1
receipt = LineId (mkId 11) 2


spec :: Spec
spec = describe "outstandingOn" $ do
    it "FR-HIS-012 counts only the entries and the settlements up to the day" $ do
        let
            state = stateOf settledTwice
        on (fromGregorian 2026 2 28) state `shouldBe` []
        on (march 9) state `shouldBe` [(sale, Origination, 1000, Nothing)]
        on (march 19) state
            `shouldBe` [(sale, Origination, 700, Just (march 10)), (receipt, Resolution, 400, Just (march 10))]
    it "FR-OPN-001 settles both sides, and tells the last day of settlement" $ do
        on (march 20) (stateOf settledTwice)
            `shouldBe` [(sale, Origination, 300, Just (march 20)), (receipt, Resolution, 0, Just (march 20))]
        map isSettled (itemsOn (march 20) (stateOf settledTwice)) `shouldMatchList` [False, True]
    it "C5 does not count a cancelled clearing" $
        on (march 20) (stateOf (settledTwice <> [ClearingEvent (ClearingCancelled (mkId 21) why)]))
            `shouldBe` [(sale, Origination, 700, Just (march 10)), (receipt, Resolution, 400, Just (march 10))]
    where
        itemsOn day state = outstandingOn (bookChart state) (bookLedger state) (bookClearing state) day
