-- | 二台で書いた、文のある同じ内容の記録（eyrie の設計書 8.4「抹消できる値と`step`」）。
module Domain.Book.Step.WordingSpec (spec) where

import Control.Monad (foldM, void)
import Data.Foldable (for_)
import Data.List.NonEmpty (NonEmpty (..))
import Test.Hspec

import Data.Set qualified as Set

import Domain.Book
import Domain.Book.Step
import Domain.Book.Step.Wording (Author (..), authorOf)
import Domain.Book.Step.Writers (Cell (..))
import Domain.Event
import Domain.Management hiding (applyEvent)
import Domain.Management.Tags (Occurrence (..))
import Domain.Master.JournalTemplate (TemplateLine (..))
import Domain.Shared.Id (LineId (..))
import Support.AppFixtures (bookCreated)
import Support.Fixtures
import Support.StatementSteps
import Support.Stepping

import Domain.Asset qualified as Asset
import Domain.Asset.Resource qualified as Asset
import Domain.Book.Account qualified as Account
import Domain.Clearing qualified as Clearing
import Domain.Evidence qualified as Evidence
import Domain.Evidence.Fixture qualified as Evidence
import Domain.Fact qualified as Fact
import Domain.Ingestion qualified as Ingestion
import Domain.Ledger.Journal qualified as Journal


spec :: Spec
spec = describe "step for one content worded on two devices" do
    created <- runIO bookCreated
    statements <- runIO (expectRight "profiles and facts" (statementBase created))
    let
        cash = accountOf created "1111"
        fees = accountOf created "5111"
        owed = accountOf created "2012"
        rent = mkId 906
        line side account = TemplateLine account Nothing Nothing side Nothing
        monthly =
            RecurringInput
                "家賃"
                (Right (line Account.Debit fees :| [line Account.Credit cash]))
                (Monthly EndOfMonth)
                [(day 2027 1 1, [(1, pos 100), (2, pos 100)])]
                (day 2027 1 1)
                Nothing
                Nothing
        accrued =
            (entryOf (day 2027 1 31) fees cash 300) {
                Journal.diReversal = Just (Journal.ReversalPlan (day 2027 2 1))
                }
        settings =
            [WriteManagement (RegisterRecurring rent monthly)]
                <> posted (mkId 70) accrued
                <> posted (mkId 71) (entryOf (day 2027 1 20) cash owed 1000)
                <> posted (mkId 72) (entryOf (day 2027 1 20) owed cash 1000)
                <> [ WriteJournal (Journal.CreateDraft (mkId 73) (entryOf (day 2027 1 21) fees cash 50))
                   , WriteEvidence (Evidence.AcquireEvidence (Evidence.evd 1) (Evidence.input 'a'))
                   ]
    base <- runIO (expectRight "a book" (put statements (2, [1], decided statements settings)))
    let
        on = decided base
        beside = outcomeIn [1, 2] base
        worded text = expectRight "wording" . withWording text
        occurrence n =
            on
                [ DraftRecurrence (mkId n) (Occurrence rent (day 2027 3 31)) []
                , WriteJournal (Journal.Post (mkId n) [])
                ]
        occurrence' n = on [DraftRecurrence (mkId n) (Occurrence rent (day 2027 3 31)) []]
        undo n = on [WriteJournal (Journal.Reverse (mkId 71) (mkId n) (day 2027 1 25) why)]
        file n note source =
            WriteEvidence
                ( Evidence.AcquireEvidence
                    (Evidence.evd n)
                    (Evidence.input 'd') {
                        Evidence.eiAcquisition = Evidence.acquired {Evidence.acquisitionSource = source}
                        , Evidence.eiNote = note
                        }
                )
        clear n note =
            WriteClearing
                ( Clearing.RecordClearing
                    (mkId n)
                    ( Clearing.ClearingInput
                        owed
                        (day 2027 1 20)
                        [Clearing.AllocationInput (LineId (mkId 71) 2) (LineId (mkId 72) 1) (pos 300)]
                        note
                    )
                )
        fields = Evidence.noDocumentFields {Evidence.dfAmount = Just (yen 100), Evidence.dfContent = Just "用紙"}

    describe "worded by OWL" $
        for_
            [ ("an occurrence of a recurring transaction", occurrence 80)
            , ("a reversal", undo 80)
            ,
                ( "a reversal at the start of a period"
                , on [DraftScheduledReversal (mkId 80) (mkId 70) (day 2027 2 1)]
                )
            ,
                ( "a statement and its file"
                , on [importing created 4 [rowOf "支払" "1,000" "-200", Ingestion.RawRow ["壊れた行"]]]
                )
            , ("a file", on [file 9 Nothing Nothing])
            , ("an automatic reading", on [WriteEvidence (Evidence.RecordDocumentFields (Evidence.evd 1) fields)])
            ]
            \(what, events) -> do
                it ("FR-EYR-118 takes it once, whatever each device wrote: " <> what) $ do
                    one <- worded "甲" events
                    two <- worded "乙" events
                    one `shouldNotBe` two
                    beside one two `shouldBe` Right Together
                    beside one one `shouldBe` Right Together
                it ("reaches one state from three devices, whatever arrives first: " <> what) $ do
                    records <- traverse (`worded` events) ["甲", "乙", "丙"]
                    results <-
                        traverse
                            (expectRight "an order")
                            (ordersOf base (arrivals (zipWith (\n events' -> (n, [1, 2], events')) [3 ..] records)))
                    length results `shouldBe` 6
                    [a == b | (a, b) <- zip results (drop 1 results)] `shouldBe` replicate 5 True
    it "keeps what was done to the entry after it was first written" $ do
        one <- worded "乙" (take 1 (occurrence 80))
        two <- worded "甲" (occurrence 80)
        reached <- expectRight "both" (foldM put base [(3, [1, 2], two), (4, [1, 2], one)])
        Journal.entryStatus <$> Journal.findEntry (mkId 80) (bookLedger (judgedBook reached))
            `shouldBe` Just Journal.Posted
    describe "a draft that was edited while another device drafted the same" $ do
        one <- runIO (worded "甲" (occurrence' 80))
        two <- runIO (worded "乙" (occurrence' 80))
        drafted <- runIO (expectRight "a draft" (put base (3, [1, 2], one)))
        let
            edit text = decided drafted [WriteJournal (Journal.EditHeader (mkId 80) (day 2027 3 31) text)]
            wordsIn reached = Journal.description <$> Journal.findEntry (mkId 80) (bookLedger (judgedBook reached))
        it "FR-EYR-118 shows the edit, whatever arrives first" $ do
            results <-
                traverse
                    (expectRight "an order")
                    (ordersOf base (arrivals [(3, [1, 2], one), (4, [1, 2], two), (5, [1, 2, 3], edit "直した摘要")]))
            map wordsIn results `shouldBe` replicate 3 (Just "直した摘要")
            [a == b | (a, b) <- zip results (drop 1 results)] `shouldBe` [True, True]
        it "tells which records drafted it, also after the edit" $ do
            reached <-
                expectRight
                    "all"
                    (foldM put base [(3, [1, 2], one), (5, [1, 2, 3], edit "直した摘要"), (4, [1, 2], two)])
            recordersOf (EntryCell (mkId 80)) reached `shouldBe` Set.fromList [3, 4]
            recordersOf (EntryCell (mkId 80)) drafted `shouldBe` Set.fromList [3]
        it "asks when the other device drafted something else, or edited its own draft" $ do
            edited <- expectRight "an edit" (put drafted (5, [1, 2, 3], edit "直した摘要"))
            let
                other = on [DraftRecurrence (mkId 80) (Occurrence rent (day 2027 2 28)) []]
            void (put edited (4, [1, 2], other)) `shouldBe` Left (OverwritesUnknown (EntryCell (mkId 80)))
            void (put edited (4, [1, 2], two <> edit "別の摘要"))
                `shouldBe` Left (OverwritesUnknown (EntryCell (mkId 80)))
        it "does not take an edit by one that knew none of the drafts" $
            void (put drafted (5, [1, 2], edit "直した摘要"))
                `shouldBe` Left (OverwritesUnknown (EntryCell (mkId 80)))
        it "asks when the draft was discarded, which the other device did not know" $ do
            let
                discard = decided drafted [WriteJournal (Journal.DiscardDraft (mkId 80))]
            for_
                ( ordersOf
                    drafted
                    [[(4, [1, 2], two), (5, [1, 2, 3], discard)], [(5, [1, 2, 3], discard), (4, [1, 2], two)]]
                )
                $ (`shouldBe` Left (OverwritesUnknown (EntryCell (mkId 80)))) . void
        it "asks when the edited draft was discarded, whichever of the two arrives first" $ do
            edited <- expectRight "an edit" (put drafted (5, [1, 2, 3], edit "直した摘要"))
            let
                discard = decided edited [WriteJournal (Journal.DiscardDraft (mkId 80))]
            for_ (arrivals [(4, [1, 2], two), (6, [1, 2, 3, 5], discard)]) \order ->
                void (foldM put edited order) `shouldBe` Left (OverwritesUnknown (EntryCell (mkId 80)))
        it "asks when the other device also posted it, without knowing the edit" $
            for_ (arrivals [(4, [1, 2], occurrence 80), (5, [1, 2, 3], edit "直した摘要")]) \order ->
                void (foldM put drafted order) `shouldSatisfy` either (const True) (const False)
        it "takes a posting that knew only one of two equal drafts, but not one that did not know the edit" $ do
            let
                posting = decided drafted [WriteJournal (Journal.Post (mkId 80) [])]
            edited <- expectRight "an edit" (put drafted (5, [1, 2, 3], edit "直した摘要"))
            void (put edited (6, [1, 2, 3], posting)) `shouldBe` Left (OverwritesUnknown (EntryCell (mkId 80)))
            void (put edited (6, [1, 2, 3, 5], posting)) `shouldBe` Right ()
            results <-
                traverse
                    (expectRight "an order")
                    (ordersOf drafted (arrivals [(4, [1, 2], two), (6, [1, 2, 3], posting)]))
            [a == b | (a, b) <- zip results (drop 1 results)] `shouldBe` [True]
        it "takes a draft made again by one that knew only one of the two as a mistake" $
            for_ (arrivals [(3, [1, 2], one), (4, [1, 2], two)]) \order -> do
                reached <- expectRight "both" (foldM put base order)
                void (put reached (6, [1, 2, 3], one)) `shouldSatisfy` either (const True) (const False)

    it "still asks when the contents differ" $ do
        one <- worded "甲" (occurrence 80)
        beside one (on [DraftRecurrence (mkId 80) (Occurrence rent (day 2027 2 28)) []])
            `shouldBe` Right Chosen

    describe "whose words the summary of an entry is" $ do
        let
            drafted origin' key =
                [ JournalEvent (Journal.JournalDrafted e)
                | Right e <-
                    [ Journal.createAmendment
                        (mkId 80)
                        (entryOf (day 2027 1 31) fees cash 10) {
                            Journal.diKind = kindFor origin'
                            , Journal.diOrigin = origin'
                            , Journal.diPostingKey = key
                            }
                    ]
                ]
            kindFor = \case Journal.OpeningBalance _ -> Journal.Opening; _ -> Journal.Regular
            decided' = Journal.FromDecisions (mkId 5 :| [])
            disposal n =
                AssetEvent
                    (Asset.AssetDisposed (mkId 6) (Asset.Disposal (day 2027 1 31) (mkId 7) (mkId 5) (mkId n) (yen 0) why))
            authors following = map (authorOf following)
        it "takes a depreciation and a disposal as worded by OWL" $ do
            authors [] (drafted decided' (Just (Journal.PostingKey "adj:dep:x:2027-01"))) `shouldBe` [Owl]
            authors [disposal 80] (drafted decided' Nothing) `shouldBe` [Owl]
        it
            "takes the entry of any other decision, a correction and an opening balance as worded by a person"
            $ do
                authors [] (drafted decided' (Just (Journal.decisionPostingKey (mkId 5)))) `shouldBe` [Person]
                authors [disposal 81] (drafted decided' Nothing) `shouldBe` [Person]
                for_
                    [ Journal.Manual why
                    , Journal.OpeningBalance why
                    , Journal.CorrectionOf (mkId 70) why (mkId 5 :| [])
                    , Journal.AdjustmentOf (mkId 70) (mkId 5 :| [])
                    ]
                    \origin' -> authors [] (drafted origin' Nothing) `shouldBe` [Person]

    describe "worded by a person" $ do
        for_
            [
                ( "an entry"
                , on [WriteJournal (Journal.CreateDraft (mkId 80) (entryOf (day 2027 1 22) fees cash 10))]
                )
            , ("an edit of a draft", on [WriteJournal (Journal.EditHeader (mkId 73) (day 2027 1 23) "別の摘要")])
            ,
                ( "a revision of a fact"
                , on
                    [ WriteFact
                        ( Fact.ReviseFact
                            (Fact.KnowledgeInput (day 2027 2 11) Nothing)
                            (mkId 50)
                            Fact.CorrectsRecord
                            (factOf 200)
                            why
                        )
                    ]
                )
            , ("a file with a note", on [file 9 (Just "控え") Nothing])
            , ("a file with its source", on [file 9 Nothing (Just "取引先のサイト")])
            , ("confirmed fields", on [WriteEvidence (Evidence.ConfirmDocumentFields (Evidence.evd 1) fields)])
            , ("a clearing with a memo", on [clear 80 (Just "メモ")])
            ]
            \(what, events) -> it ("asks even when both wrote the same: " <> what) $ do
                other <- worded "別" events
                beside events events `shouldBe` Right Chosen
                beside events other `shouldBe` Right Chosen
        it "takes the same once when nothing is written there" $ do
            let
                amountOnly = Evidence.noDocumentFields {Evidence.dfAmount = Just (yen 100)}
                confirmed = on [WriteEvidence (Evidence.ConfirmDocumentFields (Evidence.evd 1) amountOnly)]
            beside confirmed confirmed `shouldBe` Right Together
            beside (on [clear 80 Nothing]) (on [clear 81 Nothing]) `shouldBe` Right Together
        it "asks when two devices record one clearing under two ids with a memo" $ do
            beside (on [clear 80 (Just "メモ")]) (on [clear 81 (Just "メモ")]) `shouldBe` Right Chosen
            beside (on [clear 80 (Just "甲")]) (on [clear 81 (Just "乙")]) `shouldBe` Right Chosen
