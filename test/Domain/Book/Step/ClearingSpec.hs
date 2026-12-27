-- | 届いた消込の記録（eyrie の設計書 8.4「消込と照合」）。
module Domain.Book.Step.ClearingSpec (spec) where

import Control.Monad (foldM)
import Test.Hspec

import Domain.Book
import Domain.Book.Step
import Domain.Shared.Id (LineId (..))
import Support.AppFixtures (bookCreated)
import Support.Fixtures
import Support.Stepping

import Domain.Clearing qualified as Clearing
import Domain.Correction qualified as Correction
import Domain.Ledger.Journal qualified as Journal


spec :: Spec
spec = describe "step for clearings" $ do
    created <- runIO bookCreated
    let
        empty = nothingJudged {judgedBook = created}
        cash = accountOf created "1011"
        owed = accountOf created "2012"
        date = day 2027 1 20
    -- 未払 1000 と、その支払 1000
    base <-
        runIO
            $ expectRight "a debt and its payment"
            $ put
                empty
                ( 1
                , []
                , decided
                    empty
                    (posted (mkId 1) (entryOf date cash owed 1000) <> posted (mkId 2) (entryOf date owed cash 1000))
                )
    let
        input amount =
            Clearing.ClearingInput
                owed
                date
                [Clearing.AllocationInput (LineId (mkId 1) 2) (LineId (mkId 2) 1) (pos amount)]
                Nothing
        clear n amount = WriteClearing (Clearing.RecordClearing (mkId n) (input amount))
        on judged = decided judged
        both = outcomeIn [1] base
        cleared judged =
            sum
                ( map
                    Clearing.clearedAmount
                    [ c | c <- Clearing.findAllClearings (bookClearing (judgedBook judged)), not (Clearing.isCancelled c)
                    ]
                )

    it "FR-CLR takes two clearings of one debt within what remains, and asks when they exceed it" $ do
        both (on base [clear 11 300]) (on base [clear 12 400]) `shouldBe` Right Together
        both (on base [clear 11 700]) (on base [clear 12 400]) `shouldBe` Right Chosen
    it "counts the same clearing recorded on two devices once, and finds it by both ids" $ do
        let
            x = (2, [1], on base [clear 12 1000])
            y = (3, [1], on base [clear 11 1000])
        one <- expectRight "x then y" (foldM put base [x, y])
        Right one `shouldBe` foldM put base [y, x]
        cleared one `shouldBe` 1000
        [ Clearing.clearingId <$> Clearing.findClearing (mkId n) (bookClearing (judgedBook one))
          | n <- [11, 12]
          ]
            `shouldBe` [Just (mkId 11), Just (mkId 11)]
    it "counts the same clearing recorded twice on one device twice" $ do
        after' <-
            expectRight
                "twice"
                (foldM put base [(2, [1], on base [clear 11 300]), (3, [1, 2], on base [clear 12 300])])
        cleared after' `shouldBe` 600
    it "pairs up equal clearings in the same way whatever arrives first" $ do
        let
            x = (2, [1], on base [clear 14 300])
            again = (3, [1, 2], on base [clear 11 300])
            y = (4, [1], on base [clear 13 300])
            z = (5, [1], on base [clear 12 300])
            orders = [[x, again, y, z], [x, y, again, z], [y, x, again, z], [y, z, x, again], [z, x, y, again]]
        results <- traverse (expectRight "an order") (ordersOf base orders)
        map cleared results `shouldBe` replicate 5 600
        [r == s | (r, s) <- zip results (drop 1 results)] `shouldBe` replicate 4 True
    it "J10 asks when a debt is cleared while its entry is reversed" $
        both (on base [clear 11 300]) (on base [WriteJournal (Journal.Reverse (mkId 1) (mkId 21) date why)])
            `shouldBe` Right Chosen

    describe "取消と訂正" $ do
        one <- runIO (expectRight "a clearing" (put base (2, [1], on base [clear 11 300])))
        let
            beside = outcomeIn [1, 2] one
            cancel r = on one [WriteClearing (Clearing.CancelClearing (mkId 11) (reason r))]
            correct n amount r = on one [WriteClearing (Clearing.CorrectClearing (mkId 11) (mkId n) (input amount) (reason r))]
        it "takes the same cancellation once, and asks when the reasons differ" $ do
            beside (cancel "誤り") (cancel "誤り") `shouldBe` Right Together
            beside (cancel "誤り") (cancel "重複") `shouldBe` Right Chosen
        it "asks when a clearing is corrected in two ways, or cancelled beside a correction" $ do
            beside (correct 12 400 "誤り") (correct 13 500 "誤り") `shouldBe` Right Chosen
            beside (correct 12 400 "誤り") (cancel "誤り") `shouldBe` Right Chosen
        it "takes the same correction once" $
            beside (correct 12 400 "誤り") (correct 13 400 "誤り") `shouldBe` Right Together
        it "asks when a clearing is cancelled by someone who did not know of an equal one" $ do
            let
                equal = (4, [1], on base [clear 12 300])
                stop = (3, [1, 2], cancel "誤り")
            [() | Right _ <- ordersOf one [[equal, stop], [stop, equal]]] `shouldBe` []
        it "asks when a merged clearing is cancelled under each of its two ids for different reasons" $ do
            merged <- expectRight "merged" (put one (4, [1], on base [clear 12 300]))
            let
                stop n r = decided merged [WriteClearing (Clearing.CancelClearing (mkId n) (reason r))]
            outcomeIn [1, 2, 4] merged (stop 11 "誤り") (stop 12 "重複") `shouldBe` Right Chosen
            outcomeIn [1, 2, 4] merged (stop 11 "誤り") (stop 12 "誤り") `shouldBe` Right Together
        it "refuses a correction that does not cancel the clearing it replaces" $
            put one (3, [1, 2], drop 1 (correct 12 400 "誤り")) `shouldSatisfy` \case Left (DecidedOtherwise _ _) -> True; _ -> False
        it "takes the reversal of an entry together with its clearings" $
            put
                one
                (3, [1, 2], on one [CorrectJournal (Correction.ReverseWithClearings (mkId 1) (mkId 21) date why)])
                `shouldSatisfy` either (const False) (const True)
        it "asks when a second clearing arrives beside the reversal of an entry with its clearings" $
            beside
                (on one [CorrectJournal (Correction.ReverseWithClearings (mkId 1) (mkId 21) date why)])
                (on one [clear 12 200])
                `shouldBe` Right Chosen
