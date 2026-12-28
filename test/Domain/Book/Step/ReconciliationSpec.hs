-- | 届いた照合の記録（eyrie の設計書 8.4「消込と照合」）。
module Domain.Book.Step.ReconciliationSpec (spec) where

import Data.Foldable (for_)
import Data.List.NonEmpty (NonEmpty (..))
import Test.Hspec

import Domain.Book
import Domain.Book.Account (Side (..))
import Domain.Book.Step
import Domain.Event
import Domain.Ingestion (IngestionCommand (..))
import Domain.Ledger.Journal (LineInput (..))
import Domain.Management.Tags (emptyLineTags)
import Domain.Reconciliation
import Domain.Reconciliation.Pair (Pair (..))
import Domain.Shared.Actor (declaredUser)
import Domain.Shared.DateRange (mkDateRange)
import Domain.Shared.Id (LineId (..))
import Support.AppFixtures (bookCreated)
import Support.Fixtures
import Support.StatementSteps
import Support.Stepping

import Domain.Decision qualified as Decision
import Domain.Evidence qualified as Evidence
import Domain.Ledger.Journal qualified as Journal


spec :: Spec
spec = describe "step for reconciliations" $ do
    created <- runIO bookCreated
    base <- runIO (expectRight "profiles and facts" (statementBase created))
    let
        on = decided
        atBank = accountOf created "1012"
        owed = accountOf created "2012"
        person = declaredUser "owner"
        february = assured (mkDateRange (day 2027 2 1) (day 2027 2 28))
        lineOn account side amount = LineInput account Nothing side (pos amount) Nothing Nothing Nothing Nothing emptyLineTags
        paid entry amount = posted (mkId entry) (entryOf (day 2027 2 12) owed atBank amount)
        decidedPayment =
            WriteDecision
                ( Decision.RecordDecision
                    (mkId 60)
                    (decisionInput (Decision.Postings (lineOn owed Debit 200 :| [lineOn atBank Credit 200]) Nothing))
                    (Just (Decision.JournalTarget (mkId 80) Journal.Regular "支払" True Nothing [] Nothing))
                )
        first' = mkId 1100
        second' = mkId 1101
        write = map WriteReconciliation
        start n replacing = StartReconciliation (mkId n) atBank [mkId 701] february Nothing replacing
        entryLine n = LineId (mkId n) 2
        pair row n why' = PairItems (mkId 90) row (entryLine n) (ManualPair why')
        trace row n = PairItems (mkId 90) row (entryLine n) UseTrace
        confirm n = ConfirmReconciliation (mkId n) person
        ready =
            on
                base
                ( [ importing created 1 [rowOf "支払" "1,000" "-200", rowOf "引落し" "700" "-300"]
                  , WriteIngestion (IdentifyObservation first' (mkId 50) person why)
                  , decidedPayment
                  ]
                    <> paid 81 200
                    <> paid 82 300
                    <> write [start 90 Nothing]
                )
    draft <- runIO (expectRight "a draft reconciliation" (put base (2, [1], ready)))
    let
        beside x y = outcomeIn [1, 2] draft (on draft x) (on draft y)
        pairsAfter xs =
            [ fmap (map (\p -> (pairObservation p, pairLine p, pairBasis p)) . pairsOf) reached
            | reached <- ordersOf draft [xs, reverse xs]
            ]
        pairsOf = maybe [] reconciliationPairs . findReconciliation (mkId 90) . bookReconciliation . judgedBook
        confirmedOf n judged =
            [ result
            | Just rec <- [findReconciliation (mkId n) (bookReconciliation (judgedBook judged))]
            , ReconciliationConfirmedStatus _ result <- [reconciliationStatus rec]
            ]

    describe "pairs" $ do
        it "takes pairs of different rows together, and asks when a row or a line is paired twice" $ do
            beside (write [pair first' 81 why]) (write [pair second' 82 why]) `shouldBe` Right Together
            beside (write [pair first' 81 why]) (write [pair first' 82 why]) `shouldBe` Right Chosen
            beside (write [pair first' 81 why]) (write [pair second' 81 why]) `shouldBe` Right Chosen
        it "takes the same pair once whatever its reason, and keeps the traced one" $ do
            let
                x = on draft (write [trace first' 80])
                y = on draft (write [pair first' 80 why])
                z = on draft (write [pair first' 80 (reason "あ")])
            outcomeIn [1, 2] draft x y `shouldBe` Right Together
            outcomeIn [1, 2] draft y z `shouldBe` Right Together
            for_ (pairsAfter [(3, [1, 2], x), (4, [1, 2], y)]) \reached ->
                reached `shouldBe` Right [(first', entryLine 80, ViaTrace (mkId 50) (mkId 60))]
        it "checks the basis of a pair that is already there" $ do
            reached <- expectRight "a pair" (put draft (3, [1, 2], on draft (write [pair second' 82 why])))
            let
                forged =
                    ReconciliationEvent
                        (ItemsPaired (mkId 90) (Pair second' (entryLine 82) (ViaTrace (mkId 50) (mkId 60))))
            put reached (4, [1, 2], [forged]) `shouldSatisfy` (not . taken)
        it "asks when a pair is made beside a removal the other did not know" $ do
            let
                known = on draft (write [pair first' 81 why])
            reached <- expectRight "a pair" (put draft (3, [1, 2], known))
            let
                removing r = on reached (write [UnpairItems (mkId 90) first' r])
            outcomeIn [1, 2, 3] reached (removing why) (removing why) `shouldBe` Right Together
            outcomeIn [1, 2, 3] reached (removing why) (removing (reason "別")) `shouldBe` Right Chosen
            removed <- expectRight "a removal" (put reached (4, [1, 2, 3], removing why))
            put removed (5, [1, 2], known) `shouldSatisfy` (not . taken)
        it "keeps a pair beside a reversal of its entry, but not when the writer knew the reversal" $ do
            let
                pairing = on draft (write [pair first' 81 why])
                reversal = on draft [WriteJournal (Journal.Reverse (mkId 81) (mkId 85) (day 2027 2 14) why)]
            outcomeIn [1, 2] draft pairing reversal `shouldBe` Right Together
            reached <- expectRight "a reversal" (put draft (3, [1, 2], reversal))
            put reached (4, [1, 2], pairing) `shouldSatisfy` taken
            put reached (4, [1, 2, 3], pairing) `shouldSatisfy` notAllowed

    describe "differences" $
        it "takes the same explanation once, and asks when it differs or the item is paired" $ do
            let
                explain r = write [JustifyDifference (mkId 90) (Left first') TimingDifference r]
            beside (explain why) (explain why) `shouldBe` Right Together
            beside (explain why) (explain (reason "別")) `shouldBe` Right Chosen
            beside (explain why) (write [pair first' 81 why]) `shouldBe` Right Chosen
            beside (explain why) (write [JustifyDifference (mkId 90) (Left second') OtherDifference why])
                `shouldBe` Right Together

    describe "confirmations" $ do
        let
            confirming' = write [confirm 90]
        it "asks when it is confirmed beside a pair, a removal or an explanation" $ do
            beside confirming' (write [pair first' 81 why]) `shouldBe` Right Chosen
            beside confirming' (write [JustifyDifference (mkId 90) (Left first') TimingDifference why])
                `shouldBe` Right Chosen
            beside confirming' confirming' `shouldBe` Right Together
        it "keeps the result the writer saw beside postings, reversals and imports of its period" $ do
            let
                reversal =
                    [WriteJournal (Journal.Reverse (mkId 82) (mkId 85) (day 2027 2 14) why)]
                overlapping = [importing created 2 [rowOf "支払" "1,000" "-200"]]
            for_ [paid 86 500, reversal, overlapping] \other ->
                beside confirming' other `shouldBe` Right Together
            seen <- expectRight "alone" (put draft (3, [1, 2], on draft confirming'))
            moved <- expectRight "a posting" (put draft (4, [1, 2], on draft (paid 86 500)))
            late <- expectRight "beside" (put moved (3, [1, 2], on draft confirming'))
            confirmedOf 90 late `shouldBe` confirmedOf 90 seen
            length (confirmedOf 90 late) `shouldBe` 1
            -- 照合している行を知らずに取り込んだ、識別子の小さい行があると、照合している行の方が重複の扱いになる
            overlapped <-
                expectRight
                    "an import"
                    (put draft (4, [1], on base [importing created 0 [rowOf "引落し" "700" "-300"]]))
            still <- expectRight "beside" (put overlapped (3, [1, 2], on draft confirming'))
            confirmedOf 90 still `shouldBe` confirmedOf 90 seen
        it "refuses a result that leaves out a posting the writer knew" $ do
            moved <- expectRight "a posting" (put draft (4, [1, 2], on draft (paid 86 500)))
            put moved (5, [1, 2, 4], on draft confirming') `shouldSatisfy` refusedOtherwise
        it "asks when two reconciliations replace the same one" $ do
            old <- expectRight "a confirmed reconciliation" (put draft (3, [1, 2], on draft confirming'))
            both <-
                expectRight
                    "two drafts"
                    (put old (4, [1, 2, 3], on old (write [start 91 (Just (mkId 90)), start 92 (Just (mkId 90))])))
            outcomeIn [1, 2, 3, 4] both (on both (write [confirm 91])) (on both (write [confirm 92]))
                `shouldBe` Right Chosen

    describe "starts" $
        it "takes a start beside a withdrawal of the evidence of its balance" $ do
            let
                manual = write [StartReconciliation (mkId 93) atBank [mkId 701] february (Just balance) Nothing]
                balance = ManualBalance (day 2027 2 28) (yen 700) (mkId 751)
            beside manual [WriteEvidence (Evidence.WithdrawEvidence (mkId 751) why)] `shouldBe` Right Together
            beside (write [start 94 Nothing]) (write [start 95 Nothing]) `shouldBe` Right Together
