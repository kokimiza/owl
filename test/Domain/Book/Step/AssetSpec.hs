-- | 届いた固定資産の記録（eyrie の設計書 8.4「固定資産の見積りの変更・処分と償却」）。
module Domain.Book.Step.AssetSpec (spec) where

import Data.Foldable (for_)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Data.Time.Calendar (Day)
import Test.Hspec

import Data.Map.Strict qualified as Map

import Domain.Asset
    ( AssetAccounts (..)
    , AssetCommand (..)
    , AssetEvent (..)
    , DisposalAccounts (..)
    , EstimateInput (..)
    , ResourceInput (..)
    , valuationDisposal
    )
import Domain.Asset.Resource (Disposal (..), EconomicResource (..), EstimateVersion (..))
import Domain.Book
import Domain.Book.Account (AccountCommand (..), Side (..))
import Domain.Book.Step
import Domain.Event
import Domain.Ledger.Journal (LineInput (..))
import Domain.Ledger.JournalEntry.Entry (JournalEntry (..))
import Domain.Management.Tags (emptyLineTags)
import Domain.Period.FiscalYear (PeriodId (..))
import Domain.Shared.Month (monthEnd)
import Domain.Shared.Ref (EntityRef (..))
import Support.AppFixtures (bookCreated)
import Support.Fixtures
import Support.Stepping

import Domain.Asset qualified as Asset
import Domain.Decision qualified as Decision
import Domain.Fact qualified as Fact
import Domain.Ledger.Journal qualified as Journal
import Domain.Policy qualified as Policy


spec :: Spec
spec = describe "step for fixed assets" $ do
    created <- runIO bookCreated
    let
        on = decided
        write = map WriteAsset
        resource = mkId 901
        machine = accountOf created "1111"
        accumulated = accountOf created "1119"
        expense = accountOf created "5111"
        owed = accountOf created "2012"
        cash = accountOf created "1011"
        gain = accountOf created "4102"
        loss = accountOf created "5301"
        accounts = AssetAccounts machine accumulated expense
        fact n kind =
            WriteFact
                ( Fact.RecordFact
                    (Fact.KnowledgeInput (day 2027 1 10) Nothing)
                    (mkId n)
                    Fact.AsConfirmed
                    (Fact.Manual why)
                    (ofKind kind)
                )
        ofKind kind = (factOf 600) {Fact.kind = kind}
        input = ResourceInput "加工機" (day 2027 1 10) Nothing Nothing [mkId 50]
        lineOn account side = LineInput account Nothing side (pos 600) Nothing Nothing Nothing (Just resource) emptyLineTags
        recognized =
            WriteDecision
                ( Decision.RecordDecision
                    (mkId 60)
                    ( ( decisionInput
                            (Decision.Postings (lineOn machine Debit :| [(lineOn owed Credit) {liResource = Nothing}]) Nothing)
                      ) {
                        Decision.inputTreatment = Policy.CapitalizePPE
                        , Decision.inputSubjects = RefResource resource :| []
                        , Decision.inputEffectiveOn = day 2027 1 10
                        }
                    )
                    (Just (Decision.JournalTarget (mkId 70) Journal.Regular "取得" True Nothing [] Nothing))
                )
        valued life =
            EstablishValuation resource (mkId 60) (mkId 61) accounts (yen 600) (EstimateInput life (yen 0)) why
        available date = MarkAvailable resource date why
        deprecate month n post = depreciateOn (monthEnd (day 2027 month 1)) month n post
        depreciateOn :: Day -> Int -> Int -> Bool -> AssetCommand
        depreciateOn date month n post =
            RunDepreciation
                (PeriodId (periodName month))
                date
                (Map.singleton resource (mkId n, mkId (n + 100)))
                post
        revise n life date = ReviseEstimate resource (mkId n) date (EstimateInput life (yen 0)) why
        dispose n month = disposeWith n month 100
        disposeWith n month proceeds =
            DisposeAsset
                resource
                (mkId 51)
                (mkId n)
                (mkId (n + 100))
                (monthEnd (day 2027 month 1))
                (yen proceeds)
                (DisposalAccounts cash gain loss)
                why
                True
        start = nothingJudged {judgedBook = created}
        facts =
            on
                start
                [ fact 50 Fact.ResourceAcquisition
                , fact 51 Fact.ResourceDisposal
                , fact 52 Fact.Purchase
                , WriteFact
                    ( Fact.RecordFact
                        (Fact.KnowledgeInput (day 2027 1 10) Nothing)
                        (mkId 53)
                        Fact.AsDraft
                        (Fact.Manual why)
                        (ofKind Fact.Purchase)
                    )
                ]
    base <- runIO (expectRight "facts" (put start (1, [], facts)))
    let
        registering = on base (write [RegisterResource resource input])
    registered <- runIO (expectRight "a resource" (put base (2, [1], registering)))
    ready <-
        runIO
            ( expectRight
                "a recognition"
                (put registered (3, [1, 2], on registered (recognized : write [available (day 2027 1 10)])))
            )
    valuedAsset <-
        runIO (expectRight "a valuation" (put ready (4, [1, 2, 3], on ready (write [valued 60]))))
    january <-
        runIO
            ( expectRight
                "a depreciation"
                (put valuedAsset (5, [1 .. 4], on valuedAsset (write [deprecate 1 200 True])))
            )
    let
        besides known at x y = outcomeIn known at (on at x) (on at y)
        beside x y = besides [1 .. 5] january (write x) (write y)
        reversed entry n = WriteJournal (Journal.Reverse (mkId entry) (mkId n) (day 2027 2 10) why)

    describe "resources" $ do
        it "takes a resource beside a retraction of its fact, and refuses a fact of another kind" $ do
            besides
                [1]
                base
                (write [RegisterResource resource input])
                [WriteFact (Fact.RetractFact (Fact.KnowledgeInput (day 2027 2 1) Nothing) (mkId 50) why)]
                `shouldBe` Right Together
            let
                forged n =
                    [ AssetEvent (ResourceRegistered (EconomicResource resource input {acquisitionFacts = [mkId n]}))
                    ]
            put base (2, [1], forged 51) `shouldSatisfy` notAllowed
            put base (2, [1], forged 52) `shouldSatisfy` taken
            put base (2, [1], forged 53) `shouldSatisfy` notAllowed
        it "takes the same first day of use once, and asks when the days differ" $ do
            let
                using date = write [available date]
                besideUse = besides [1, 2] registered
            besideUse (using (day 2027 1 10)) (using (day 2027 1 10)) `shouldBe` Right Together
            besideUse (using (day 2027 1 10)) (using (day 2027 1 11)) `shouldBe` Right Chosen

    describe "valuations" $ do
        let
            valuing = on ready (write [valued 60])
        it "asks when an asset is valued twice, and takes a stop of its accounts" $ do
            besides
                [1 .. 3]
                ready
                (write [valued 60])
                ( write
                    [EstablishValuation resource (mkId 60) (mkId 62) accounts (yen 600) (EstimateInput 60 (yen 0)) why]
                )
                `shouldBe` Right Chosen
            besides [1 .. 3] ready (write [valued 60]) [WriteAccount (DeactivateAccount expense why)]
                `shouldBe` Right Together
        it "refuses a valuation without its decision, or whose decision says otherwise" $ do
            let
                alone = [e | e@(AssetEvent _) <- valuing]
                other = on ready (write [valued 48])
            length alone `shouldBe` 1
            put ready (4, [1 .. 3], alone) `shouldSatisfy` (not . taken)
            put ready (4, [1 .. 3], [e | e <- other, not (isAsset e)] <> alone) `shouldSatisfy` notAllowed
            -- 判断を先に別の記録で確定してから、評価だけを当てることもできない
            split <- expectRight "a decision" (put ready (4, [1 .. 3], [e | e <- valuing, not (isAsset e)]))
            put split (5, [1 .. 4], alone) `shouldSatisfy` notAllowed

    describe "estimates" $ do
        it "asks when an estimate is revised twice, or beside a depreciation or its reversal" $ do
            beside [revise 62 48 (day 2027 2 1)] [revise 63 48 (day 2027 2 1)] `shouldBe` Right Chosen
            beside [revise 62 48 (day 2027 2 1)] [deprecate 2 210 True] `shouldBe` Right Chosen
            besides [1 .. 5] january (write [revise 62 48 (day 2027 2 1)]) [reversed 300 400]
                `shouldBe` Right Chosen
        it "refuses a revision whose carrying amount or replaced decision is not the one of the book" $ do
            let
                revising = on january (write [revise 62 48 (day 2027 2 1)])
            put january (6, [1 .. 5], revising) `shouldSatisfy` taken
            put january (6, [1 .. 5], [e | e <- revising, not (isSuperseded e)]) `shouldSatisfy` notAllowed
            -- 別の見積りが前の見積りを差し替えた記録に、差し替えていない見積りの版を付ける
            let
                unreplacing = [e | e <- on january (write [revise 63 48 (day 2027 2 1)]), not (isSuperseded e)]
            put january (6, [1 .. 5], [e | e <- revising, not (isAsset e)] <> unreplacing)
                `shouldSatisfy` notAllowed
            put january (6, [1 .. 5], map (withBase 1) revising) `shouldSatisfy` refusedOtherwise

    describe "depreciation" $ do
        it "asks when the same month is depreciated twice, and takes it beside other entries" $ do
            beside [deprecate 2 210 True] [deprecate 2 220 True] `shouldBe` Right Chosen
            besides
                [1 .. 5]
                january
                (write [deprecate 2 210 True])
                (posted (mkId 80) (entryOf (day 2027 2 10) owed cash 50))
                `shouldBe` Right Together
        it "takes a draft and its posting" $ do
            drafted <-
                expectRight "a draft" (put january (6, [1 .. 5], on january (write [deprecate 2 210 False])))
            put drafted (7, [1 .. 6], on drafted [WriteJournal (Journal.Post (mkId 310) [])])
                `shouldSatisfy` taken
        it "refuses an amount, a kind or a period the rule does not give" $ do
            let
                depreciating = on january (write [deprecate 2 210 True])
                marked f = [f e | e <- depreciating]
            put january (6, [1 .. 5], depreciating) `shouldSatisfy` taken
            other <-
                expectRight
                    "a revision"
                    (put january (6, [1 .. 5], on january (write [revise 62 48 (day 2027 2 1)])))
            put other (7, [1 .. 5], depreciating) `shouldSatisfy` notAllowed
            put other (7, [1 .. 6], depreciating) `shouldSatisfy` notAllowed
            marked withKey `shouldNotBe` depreciating
            put january (6, [1 .. 5], marked withKey) `shouldSatisfy` notAllowed
            marked withKind `shouldNotBe` depreciating
            put january (6, [1 .. 5], marked withKind) `shouldSatisfy` notAllowed

    describe "disposals" $ do
        it "takes a disposal with a gain, a loss, or no proceeds" $
            for_ [0, 100, 590, 5000] \proceeds -> do
                reached <-
                    expectRight
                        "a disposal"
                        (put january (6, [1 .. 5], on january (write [disposeWith 230 1 proceeds])))
                (Asset.findValuation resource (bookAssets (judgedBook reached)) >>= valuationDisposal)
                    `shouldSatisfy` (/= Nothing)
        it "asks when an asset is disposed of twice, or beside a depreciation, a reversal or a revision" $ do
            beside [dispose 230 1] [dispose 231 1] `shouldBe` Right Chosen
            besides [1 .. 5] january (write [dispose 230 1]) [reversed 300 400] `shouldBe` Right Chosen
            beside [dispose 230 1] [revise 62 48 (day 2027 2 1)] `shouldBe` Right Chosen
        it "takes a disposal beside a retraction of its fact" $
            besides
                [1 .. 5]
                january
                (write [dispose 230 1])
                [WriteFact (Fact.RetractFact (Fact.KnowledgeInput (day 2027 2 1) Nothing) (mkId 51) why)]
                `shouldBe` Right Together
        it "refuses a disposal that says other proceeds, or a decision made before" $ do
            let
                disposing = on january (write [dispose 230 1])
                other = on january (write [disposeWith 230 1 200])
                decisions = [e | e <- disposing, not (isAsset e)]
            put january (6, [1 .. 5], decisions <> [e | e <- other, isAsset e]) `shouldSatisfy` notAllowed
            split <- expectRight "a decision" (put january (6, [1 .. 5], decisions))
            put split (7, [1 .. 6], [e | e <- disposing, isAsset e]) `shouldSatisfy` notAllowed
        it "refuses a disposal that names another entry, or whose entry is of another kind" $ do
            let
                drafting =
                    on
                        january
                        ( write
                            [ DisposeAsset
                                resource
                                (mkId 51)
                                (mkId 230)
                                (mkId 330)
                                (day 2027 1 31)
                                (yen 100)
                                (DisposalAccounts cash gain loss)
                                why
                                False
                            ]
                        )
                naming = \case
                    AssetEvent (AssetDisposed i (Disposal date fact' decision _ proceeds r)) ->
                        AssetEvent (AssetDisposed i (Disposal date fact' decision (mkId 999) proceeds r))
                    event -> event
            put january (6, [1 .. 5], drafting) `shouldSatisfy` taken
            put january (6, [1 .. 5], map naming drafting) `shouldSatisfy` notAllowed
            put january (6, [1 .. 5], map withKind drafting) `shouldSatisfy` notAllowed
    where
        periodName :: Int -> Text
        periodName month = if month < 10 then "2027-0" <> digit month else "2027-" <> digit month
        digit = \case 1 -> "1"; 2 -> "2"; _ -> "3"
        isAsset = \case AssetEvent _ -> True; _ -> False
        isSuperseded = \case DecisionEvent (Decision.DecisionSuperseded {}) -> True; _ -> False
        withBase n = \case
            AssetEvent (AssetEstimateRevised i version) -> AssetEvent (AssetEstimateRevised i version {carryingBase = yen n})
            event -> event
        withKey = onEntry \e -> e {postingKey = Just (Journal.PostingKey "adj:dep:x:2027-02")}
        withKind = onEntry \e -> e {entryKind = Journal.Regular}
        onEntry change = \case
            JournalEvent (Journal.JournalDrafted e) -> JournalEvent (Journal.JournalDrafted (change e))
            event -> event
