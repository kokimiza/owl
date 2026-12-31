-- | 届いた管理会計の記録（eyrie の設計書 8.4「定期取引・期首の取崩し・予算・配賦」）。
module Domain.Book.Step.ManagementSpec (spec) where

import Data.Foldable (for_)
import Data.List.NonEmpty (NonEmpty (..))
import Test.Hspec

import Data.Map.Strict qualified as Map

import Domain.Book
import Domain.Book.Account (Side (..))
import Domain.Book.Step
import Domain.Event
import Domain.Ledger.Journal (DraftInput (..), LineInput (..), ReversalPlan (..))
import Domain.Management
import Domain.Management.Tags
import Domain.Master.JournalTemplate
    ( JournalTemplateCommand (..)
    , JournalTemplateInput (..)
    , TemplateLine (..)
    )
import Domain.Shared.Id (LineId (..))
import Support.AppFixtures (bookCreated)
import Support.Fixtures
import Support.Stepping

import Domain.Ledger.Journal qualified as Journal
import Domain.Period.FiscalYear qualified as Period


spec :: Spec
spec = describe "step for management accounting" $ do
    created <- runIO bookCreated
    let
        start = nothingJudged {judgedBook = created}
        cash = accountOf created "1111"
        fees = accountOf created "5111"
        axis = mkId 901
        value = mkId 902
        other = mkId 903
        shop = mkId 904
        office = mkId 905
        rent = mkId 906
        phone = mkId 907
        template = mkId 908
        budget = mkId 909
        rule = mkId 910
        accrual = mkId 70
        valued i code = DimensionValue i code ("値" <> code) (day 2027 1 1) Nothing
        unit code = DepartmentInput code ("部門" <> code) (day 2027 1 1)
        lineOf amount account side = TemplateLine account Nothing Nothing side amount
        both amount = lineOf amount fees Debit :| [lineOf amount cash Credit]
        dictionary name = JournalTemplateInput name [] "電話代" (both Nothing)
        repeating how =
            RecurringInput
                "家賃"
                how
                (Monthly EndOfMonth)
                [(day 2027 1 1, priced 100)]
                (day 2027 1 1)
                Nothing
                Nothing
        priced n = [(1, pos n), (2, pos n)]
        accrued = (entryOf (day 2027 1 31) fees cash 300) {diReversal = Just (ReversalPlan (day 2027 2 1))}
        write = map WriteManagement
        setting =
            write
                [ RegisterDimension axis "製品"
                , AddDimensionValue axis (valued value "A")
                , AddDimensionValue axis (valued other "B")
                , RegisterDepartment shop (unit "S")
                , RegisterDepartment office (unit "O")
                , AdoptHierarchyVersion (day 2027 1 1) [(shop, Nothing), (office, Nothing)] why
                , RegisterRecurring rent (repeating (Right (both Nothing)))
                , RecordBudgetEdition budget (Period.fiscalYearId year) (edition "当初" 100)
                , AdoptAllocationVersion rule (version (day 2027 1 1) "面積")
                ]
                <> [WriteJournalTemplate (RegisterJournalTemplate template (dictionary "電話"))]
                <> write [RegisterRecurring phone (repeating (Left template))]
                <> posted accrual accrued
        year = case Period.fiscalYears (bookYears created) of
            found : _ -> found
            [] -> error "fixture: no year"
        edition label amount =
            BudgetEdition label why (Map.singleton (BudgetCellKey fees january emptyLineTags) (yen amount))
        january = periodKeyOfDay (day 2027 1 1)
        version from name =
            AllocationVersion
                name
                from
                fees
                emptyLineTags
                (emptyLineTags {tagDepartment = Just shop} :| [emptyLineTags {tagDepartment = Just office}])
                AreaBasis
                SameLineAllocation
    base <- runIO (expectRight "the settings" (put start (1, [], decided start setting)))
    let
        on = decided base
        beside x y = outcomeIn [1] base (on x) (on y)
        tagging tags = (entryOf (day 2027 3 1) fees cash 500) {diLines = map (withTags tags) (diLines plain)}
        plain = entryOf (day 2027 3 1) fees cash 500
        withTags tags l = l {liTags = tags}
        ofValue i = emptyLineTags {tagCustom = Map.singleton axis i}
        ofShop = emptyLineTags {tagDepartment = Just shop}

    describe "dimensions and departments" $ do
        it "takes the same change or stop once, and asks when they differ" $ do
            let
                rename i code r = write [ChangeDimensionValue axis (valued i code) (reason r)]
                stop r = write [DeactivateDimension axis (reason r)]
                close date r = write [CloseDepartment shop date (reason r)]
            beside (rename value "C" "改名") (rename value "C" "改名") `shouldBe` Right Together
            beside (rename value "C" "改名") (rename value "D" "改名") `shouldBe` Right Chosen
            beside (rename value "C" "改名") (rename value "C" "誤字") `shouldBe` Right Chosen
            beside (rename value "C" "改名") (rename other "D" "改名") `shouldBe` Right Together
            beside (rename value "C" "改名") (rename other "C" "改名") `shouldBe` Right Chosen
            beside (stop "不要") (stop "不要") `shouldBe` Right Together
            beside (stop "不要") (stop "重複") `shouldBe` Right Chosen
            beside (close (day 2027 3 31) "閉店") (close (day 2027 3 31) "閉店") `shouldBe` Right Together
            beside (close (day 2027 3 31) "閉店") (close (day 2027 4 1) "閉店") `shouldBe` Right Chosen
        it "takes a stop, a closing or a new hierarchy beside an entry that uses the value" $ do
            let
                using tags = posted (mkId 71) (tagging tags)
            beside (write [DeactivateDimension axis why]) (using (ofValue value)) `shouldBe` Right Together
            beside (write [CloseDepartment shop (day 2027 1 31) why]) (using ofShop) `shouldBe` Right Together
            beside
                (write [AdoptHierarchyVersion (day 2027 2 1) [(shop, Nothing), (office, Just shop)] why])
                (using ofShop)
                `shouldBe` Right Together
        it "takes a new value beside the stop of its dimension, and asks when two take one code" $ do
            let
                add i code = write [AddDimensionValue axis (valued (mkId i) code)]
                open i code = write [RegisterDepartment (mkId i) (unit code)]
            beside (add 921 "C") (write [DeactivateDimension axis why]) `shouldBe` Right Together
            beside (add 921 "C") (add 922 "D") `shouldBe` Right Together
            beside (add 921 "C") (add 922 "C") `shouldBe` Right Chosen
            beside (open 921 "T") (open 922 "U") `shouldBe` Right Together
            beside (open 921 "T") (open 922 "T") `shouldBe` Right Chosen
        it "asks when the parents of departments are changed twice, even from different days" $ do
            let
                under date parent r = write [AdoptHierarchyVersion date [(shop, Nothing), (office, parent)] (reason r)]
            beside (under (day 2027 4 1) (Just shop) "改編") (under (day 2027 4 1) (Just shop) "改編")
                `shouldBe` Right Together
            beside (under (day 2027 4 1) (Just shop) "改編") (under (day 2027 4 1) Nothing "改編")
                `shouldBe` Right Chosen
            beside (under (day 2027 4 1) (Just shop) "改編") (under (day 2027 7 1) Nothing "改編")
                `shouldBe` Right Chosen

    describe "assignments of lines" $ do
        let
            assign line tags r = write [ReassignLineTags accrual line tags (reason r)]
        it
            "takes changes of different lines in either order, and asks when one line is changed to two values"
            $ do
                beside (assign 1 ofShop "付替え") (assign 2 ofShop "付替え") `shouldBe` Right Together
                beside (assign 1 ofShop "付替え") (assign 1 ofShop "付替え") `shouldBe` Right Together
                beside (assign 1 ofShop "付替え") (assign 1 (ofValue value) "付替え") `shouldBe` Right Chosen
        it "takes a change beside a stop of the value, and refuses a value that is not registered" $ do
            beside (assign 1 (ofValue value) "付替え") (write [DeactivateDimension axis why])
                `shouldBe` Right Together
            beside (assign 1 ofShop "付替え") (write [CloseDepartment shop (day 2027 1 2) why])
                `shouldBe` Right Together
            let
                forged tags =
                    [ManagementEvent (LineTagsReassigned (TagReassignment accrual 1 emptyLineTags tags why))]
            put base (2, [1], forged (ofValue value)) `shouldSatisfy` taken
            put base (2, [1], forged (ofValue (mkId 999))) `shouldSatisfy` notAllowed
            put base (2, [1], forged emptyLineTags {tagDepartment = Just (mkId 999)}) `shouldSatisfy` notAllowed
            put base (2, [1], forged emptyLineTags {tagOffice = Just (mkId 999)}) `shouldSatisfy` notAllowed
        it "J9 takes a reversal beside a change of assignment, and keeps what the writer knew" $ do
            let
                undo = [WriteJournal (Journal.Reverse accrual (mkId 75) (day 2027 1 31) why)]
                tagsOf judged =
                    map Journal.lineTags . Journal.journalLines
                        <$> Journal.findEntry (mkId 75) (bookLedger (judgedBook judged))
            beside undo (assign 1 ofShop "付替え") `shouldBe` Right Together
            assigned <- expectRight "an assignment" (put base (2, [1], on (assign 1 ofShop "付替え")))
            unknowing <- expectRight "a reversal" (put assigned (3, [1], on undo))
            tagsOf unknowing `shouldBe` Just [emptyLineTags, emptyLineTags]
            knowing <- expectRight "a reversal" (put assigned (3, [1, 2], decided assigned undo))
            tagsOf knowing `shouldBe` Just [ofShop, emptyLineTags]
        it "FR-EYR-030 takes that reversal whatever its wording, but not with another entry confirmed" $ do
            assigned <- expectRight "an assignment" (put base (2, [1], on (assign 1 ofShop "付替え")))
            let
                undone = on [WriteJournal (Journal.Reverse accrual (mkId 75) (day 2027 1 31) why)]
            reworded <- expectRight "other wording" (withWording "別の摘要" undone)
            reworded `shouldNotBe` undone
            put assigned (3, [1], reworded) `shouldSatisfy` taken
            let
                reversedOnly = take 1 reworded
                confirmedElsewhere = [JournalEvent (Journal.JournalPosted (mkId 70) Map.empty)]
            put assigned (3, [1], reversedOnly <> confirmedElsewhere) `shouldSatisfy` refusedOtherwise
        it "J9 refuses a reversal with an assignment the line never had" $ do
            let
                undone = on [WriteJournal (Journal.Reverse accrual (mkId 75) (day 2027 1 31) why)]
                entry' = case Journal.findEntry accrual (bookLedger (judgedBook base)) of
                    Just found -> found
                    Nothing -> error "fixture: no entry"
                with other' =
                    [ case event of
                        JournalEvent (Journal.JournalDrafted _) -> JournalEvent (Journal.JournalDrafted other')
                        _ -> event
                    | event <- undone
                    ]
                reversing tags =
                    either (error . show) with (Journal.reverseEntry (const tags) (mkId 75) (day 2027 1 31) why entry')
            put base (2, [1], undone) `shouldSatisfy` taken
            put base (2, [1], reversing emptyLineTags) `shouldSatisfy` taken
            put base (2, [1], reversing ofShop) `shouldSatisfy` refusedOtherwise
        it "refuses a change that hides the assignment before it" $
            put
                base
                ( 2
                , [1]
                , [ManagementEvent (LineTagsReassigned (TagReassignment accrual 1 ofShop (ofValue value) why))]
                )
                `shouldSatisfy` refusedOtherwise

    describe "recurring transactions" $ do
        let
            draft n date amounts = [DraftRecurrence (mkId n) (Occurrence rent date) amounts]
            call n = [DraftRecurrence (mkId n) (Occurrence phone (day 2027 3 31)) []]
            reprice i from n r = write [ChangeRecurringAmount i from (priced n) (reason r)]
            stop date r = write [StopRecurring rent date (reason r)]
            book n = WriteJournal (Journal.Post (mkId n) [])
        it "takes a change of the amount beside an entry of an occurrence, and beside a stop" $ do
            beside (reprice rent (day 2027 3 1) 200 "値上げ") (draft 71 (day 2027 3 31) [] <> [book 71])
                `shouldBe` Right Together
            beside (reprice rent (day 2027 3 1) 200 "値上げ") (stop (day 2027 4 1) "解約") `shouldBe` Right Together
        it "takes a stop beside an entry of a later occurrence" $
            beside (stop (day 2027 2 1) "解約") (draft 71 (day 2027 3 31) [] <> [book 71])
                `shouldBe` Right Together
        it
            "takes changes from different days in either order, and asks when one day has two amounts or reasons"
            $ do
                beside (reprice rent (day 2027 3 1) 200 "値上げ") (reprice rent (day 2027 2 1) 150 "値上げ")
                    `shouldBe` Right Together
                beside (reprice rent (day 2027 3 1) 200 "値上げ") (reprice rent (day 2027 3 1) 200 "値上げ")
                    `shouldBe` Right Together
                beside (reprice rent (day 2027 3 1) 200 "値上げ") (reprice rent (day 2027 3 1) 150 "値上げ")
                    `shouldBe` Right Chosen
                beside (reprice rent (day 2027 3 1) 200 "値上げ") (reprice rent (day 2027 3 1) 200 "誤り")
                    `shouldBe` Right Chosen
        it "takes the same stop once, and asks when the day or the reason differs" $ do
            beside (stop (day 2027 4 1) "解約") (stop (day 2027 4 1) "解約") `shouldBe` Right Together
            beside (stop (day 2027 4 1) "解約") (stop (day 2027 5 1) "解約") `shouldBe` Right Chosen
            beside (stop (day 2027 4 1) "解約") (stop (day 2027 4 1) "移転") `shouldBe` Right Chosen
        it "asks when one occurrence is drafted twice, and takes different ones" $ do
            beside (draft 71 (day 2027 3 31) []) (draft 72 (day 2027 3 31) []) `shouldBe` Right Chosen
            beside (draft 71 (day 2027 3 31) []) (draft 72 (day 2027 4 30) []) `shouldBe` Right Together
        it "takes a change or a stop of the template beside what was written from it" $ do
            let
                shorter = (dictionary "電話") {jtLines = lineOf Nothing cash Debit :| [lineOf Nothing fees Credit]}
                longer =
                    (dictionary "電話") {
                        jtLines =
                            lineOf (Just (pos 1)) fees Debit :| [lineOf Nothing fees Debit, lineOf Nothing cash Credit]
                        }
                changes =
                    [ ChangeJournalTemplate template shorter why
                    , ChangeJournalTemplate template longer why
                    , DeactivateJournalTemplate template why
                    ]
            for_ changes \change ->
                for_
                    [ call 71
                    , reprice phone (day 2027 3 1) 200 "値上げ"
                    , write [RegisterRecurring (mkId 930) (repeating (Left template))]
                    ]
                    \written -> beside [WriteJournalTemplate change] written `shouldBe` Right Together
        it "refuses an occurrence whose day, lines or key are not those of the transaction" $ do
            let
                drafted = on (draft 71 (day 2027 3 31) [])
                forged with = [JournalEvent (Journal.JournalDrafted entry) | entry <- made with]
                made with = [e | Right e <- [Journal.createDraftEntry (mkId 71) (with (inputOf drafted))]]
                inputOf events = case [Journal.draftInputOf e | JournalEvent (Journal.JournalDrafted e) <- events] of
                    [found] -> found
                    _ -> error "fixture: no draft"
                off = Occurrence rent (day 2027 3 30)
                missing = Occurrence (mkId 999) (day 2027 3 31)
                from occurrence input =
                    input {
                        diOrigin = Journal.FromRecurrence occurrence
                        , diDate = occurrenceDay occurrence
                        , diPostingKey = Just (recurrencePostingKey occurrence)
                        }
                swapped input =
                    input {diLines = [l {liAccount = if liAccount l == fees then cash else fees} | l <- diLines input]}
                amounts input = input {diLines = [l {liAmount = pos 777} | l <- diLines input]}
                lopsided input = case diLines input of
                    l : more -> input {diLines = l {liAmount = pos 1} : more}
                    [] -> input
            forged id `shouldBe` drafted
            put base (2, [1], forged id) `shouldSatisfy` taken
            put base (2, [1], forged amounts) `shouldSatisfy` taken
            put base (2, [1], forged lopsided) `shouldSatisfy` notAllowed
            put base (2, [1], forged (from off)) `shouldSatisfy` notAllowed
            put base (2, [1], forged (from missing)) `shouldSatisfy` notAllowed
            put base (2, [1], forged swapped) `shouldSatisfy` refusedOtherwise
            put base (2, [1], forged \input -> input {diPostingKey = Nothing}) `shouldSatisfy` refusedOtherwise
            put base (2, [1], forged \input -> input {diDescription = ""}) `shouldSatisfy` (not . taken)
            -- 仕訳辞書を変えた人を知らないときも、貸借の合わない明細は受け取らない
            changed <-
                expectRight
                    "a change of the template"
                    (put base (2, [1], on [WriteJournalTemplate (DeactivateJournalTemplate template why)]))
            let
                phoned = on (call 71)
                broken =
                    [ JournalEvent (Journal.JournalDrafted e)
                    | Right e <- [Journal.createDraftEntry (mkId 71) (lopsided (inputOf phoned))]
                    ]
            put changed (3, [1], phoned) `shouldSatisfy` taken
            put changed (3, [1], broken) `shouldSatisfy` notAllowed
            -- 辞書を止めたことを知っていたなら、辞書からは作れない
            put changed (3, [1, 2], phoned) `shouldSatisfy` notAllowed
        it "FR-EYR-030 takes an occurrence whatever its wording" $ do
            reworded <- expectRight "other wording" (withWording "別" (on (draft 71 (day 2027 3 31) [])))
            reworded `shouldNotBe` on (draft 71 (day 2027 3 31) [])
            put base (2, [1], reworded) `shouldSatisfy` taken
        it "refuses amounts given twice for a line, even when the template changed unknown to the writer" $ do
            changed <-
                expectRight
                    "a change of the template"
                    (put base (2, [1], on [WriteJournalTemplate (DeactivateJournalTemplate template why)]))
            let
                pricing amounts = [ManagementEvent (RecurringAmountChanged phone (day 2027 3 1) amounts why)]
            put changed (3, [1], pricing (priced 5)) `shouldSatisfy` taken
            put changed (3, [1], pricing [(1, pos 5), (1, pos 5)]) `shouldSatisfy` notAllowed
            put base (3, [1], pricing [(3, pos 5)]) `shouldSatisfy` notAllowed

    describe "reversals at the start of a period" $ do
        let
            takedown n = [DraftScheduledReversal (mkId n) accrual (day 2027 2 1)]
            withdraw r = write [WithdrawReversal accrual (reason r)]
            undo r = [WriteJournal (Journal.Reverse accrual (mkId 75) (day 2027 1 31) (reason r))]
            book n = WriteJournal (Journal.Post (mkId n) [])
        it "takes a draft beside a withdrawal, a reversal of the entry, or a new assignment" $ do
            beside (takedown 71) (withdraw "不要") `shouldBe` Right Together
            beside (takedown 71) (undo "誤り") `shouldBe` Right Together
            beside (takedown 71) (write [ReassignLineTags accrual 1 ofShop why]) `shouldBe` Right Together
        it "takes a draft with an assignment that was changed again beside it" $ do
            let
                assign tags = write [ReassignLineTags accrual 1 tags why]
            assigned <- expectRight "an assignment" (put base (2, [1], on (assign ofShop)))
            outcomeIn
                [1, 2]
                assigned
                (decided assigned (takedown 71))
                (decided assigned (assign (ofValue value)))
                `shouldBe` Right Together
        it "asks when a draft is made beside the closing of its month" $ do
            january' <-
                expectRight
                    "the closing of January"
                    (put base (2, [1], on [closeMonth emptyCheckInputs 740 "2027-01" (judgedBook base)]))
            outcomeIn
                [1, 2]
                january'
                (decided january' (takedown 71))
                (decided january' [closeMonth emptyCheckInputs 750 "2027-02" (judgedBook january')])
                `shouldBe` Right Chosen
        it "does not let the draft that is left be confirmed" $ do
            for_ [withdraw "不要", undo "誤り"] \ending -> do
                both' <-
                    expectRight "both" (put base (2, [1], on (takedown 71)) >>= \s -> put s (3, [1], on ending))
                put both' (4, [1, 2, 3], [JournalEvent (Journal.JournalPosted (mkId 71) Map.empty)])
                    `shouldSatisfy` notAllowed
        it "asks when the reversal is confirmed beside a withdrawal or a reversal of the entry" $ do
            drafted <- expectRight "a draft" (put base (2, [1], on (takedown 71)))
            let
                confirmed = decided drafted [book 71]
            for_ [withdraw "不要", undo "誤り"] \ending ->
                outcomeIn [1] drafted (on ending) (on (takedown 72 <> [book 72]))
                    `shouldSatisfy` (/= Right Together)
            for_ [withdraw "不要", undo "誤り"] \ending -> do
                afterPosting <- expectRight "a confirmation" (put drafted (3, [1, 2], confirmed))
                put afterPosting (4, [1], on ending) `shouldSatisfy` notAllowed
                ended <- expectRight "an ending" (put drafted (4, [1], on ending))
                put ended (3, [1, 2], confirmed) `shouldSatisfy` notAllowed
        it "takes the same withdrawal once, and asks when the reasons differ or two drafts are made" $ do
            beside (withdraw "不要") (withdraw "不要") `shouldBe` Right Together
            beside (withdraw "不要") (withdraw "誤り") `shouldBe` Right Chosen
            beside (withdraw "誤り") (undo "誤り") `shouldBe` Right Together
            beside (withdraw "不要") (undo "誤り") `shouldBe` Right Chosen
            beside (takedown 71) (takedown 72) `shouldBe` Right Chosen
        it "refuses a draft whose lines or assignments the entry never had, or without a plan" $ do
            let
                drafted = on (takedown 71)
                forged with =
                    [ JournalEvent (Journal.JournalDrafted made)
                    | JournalEvent (Journal.JournalDrafted e) <- drafted
                    , Right made <- [Journal.createDraftEntry (mkId 71) (with (Journal.draftInputOf e))]
                    ]
                eachLine f input = input {diLines = map f (diLines input)}
            put base (2, [1], forged id) `shouldSatisfy` taken
            put base (2, [1], forged (eachLine (withTags ofShop))) `shouldSatisfy` refusedOtherwise
            put base (2, [1], forged (eachLine \l -> l {liAmount = pos 1})) `shouldSatisfy` refusedOtherwise
            put base (2, [1], forged \input -> input {diDate = day 2027 2 2}) `shouldSatisfy` refusedOtherwise
            put base (2, [1], forged \input -> input {diOrigin = Journal.ScheduledReversalOf (mkId 999)})
                `shouldSatisfy` notAllowed

    describe "budgets and allocations" $ do
        it "refuses an allocation without verifiable basis values even with the correct posting key" $ do
            let
                input =
                    plain {
                        diDate = day 2027 1 31
                        , diOrigin = Journal.FromAllocation rule january
                        , diPostingKey = Just (allocationPostingKey rule january)
                        }
            draft <- expectRight "an allocation draft" (Journal.createDraftEntry (mkId 71) input)
            let
                event = JournalEvent (Journal.JournalDrafted draft)
            fmap judgedBook (put base (2, [1], [event])) `shouldBe` Left (NotJudged event)
        let
            budgeting label amount = write [RecordBudgetEdition budget (Period.fiscalYearId year) (edition label amount)]
            adopting from name = write [AdoptAllocationVersion rule (version from name)]
        it "takes the same edition of a budget once, and asks when they differ" $ do
            beside (budgeting "修正" 200) (budgeting "修正" 200) `shouldBe` Right Together
            beside (budgeting "修正" 200) (budgeting "修正" 300) `shouldBe` Right Chosen
        it "reaches the same editions when one writer records the same edition again" $ do
            let
                x = (2, [1], on (budgeting "修正" 200))
                y = (3, [1], on (budgeting "修正" 200))
                z = (4, [1, 2], on (budgeting "修正" 200))
            case ordersOf base [[x, y, z], [x, z, y], [y, x, z]] of
                [a, b, c] -> do
                    fmap judgedBook a `shouldSatisfy` taken
                    b `shouldBe` a
                    c `shouldBe` a
                _ -> expectationFailure "three orders"
        it "takes versions of an allocation from different days, and asks when one day has two" $ do
            beside (adopting (day 2027 4 1) "人数") (adopting (day 2026 4 1) "旧") `shouldBe` Right Together
            beside (adopting (day 2027 4 1) "人数") (adopting (day 2027 4 1) "人数") `shouldBe` Right Together
            beside (adopting (day 2027 4 1) "人数") (adopting (day 2027 4 1) "時間") `shouldBe` Right Chosen
        it "refuses a budget for another year, or a version that repeats a day" $ do
            put
                base
                ( 2
                , [1]
                , [ManagementEvent (BudgetEditionRecorded budget (Period.FiscalYearId "FY1999") (edition "修正" 1))]
                )
                `shouldSatisfy` notAllowed
            put base (2, [1], [ManagementEvent (AllocationVersionAdopted rule (version (day 2027 1 1) "別"))])
                `shouldSatisfy` notAllowed

    it "lists the changes of assignment by line, each from the oldest" $ do
        let
            change line tags = write [ReassignLineTags accrual line tags why]
        changed <-
            expectRight
                "three changes"
                (put base (2, [1], on (change 2 ofShop <> change 1 ofShop <> change 2 (ofValue value))))
        map
            (\c -> (LineId (tagEntry c) (tagLine c), tagAfter c))
            (tagHistory (bookManagement (judgedBook changed)))
            `shouldBe` [(LineId accrual 1, ofShop), (LineId accrual 2, ofShop), (LineId accrual 2, ofValue value)]
