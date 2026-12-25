-- | 管理会計（設計書 6.24.1〜6.24.4、MG1〜MG13）のテスト。
module Domain.ManagementSpec (spec) where

import Data.Either (isRight)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (isNothing)
import Test.Hspec
import Test.QuickCheck hiding (reason)

import Data.List.NonEmpty qualified as NE
import Data.Map.Strict qualified as Map

import Domain.Book.Account hiding (applyEvent, decide)
import Domain.Evidence (SubjectEvidenceStatus (..), emptyEvidenceState)
import Domain.Ledger.Journal hiding (applyEvent, decide, management, offices)
import Domain.Management
import Domain.Management.Tags
import Domain.Master.JournalTemplate (TemplateLine (..), emptyJournalTemplates)
import Domain.Master.Office (OfficeAddress (..), OfficeId, OfficeInput (..), emptyOffices)
import Domain.Shared.DateRange (DateRange, mkDateRange)
import Query.DimensionView
import Query.RecurringView
import Query.ReversalView
import Support.Fixtures
import Support.LedgerFixtures

import Domain.Book.Account qualified as Account
import Domain.Ledger.Journal qualified as Journal
import Domain.Master.Office qualified as Office


dimId :: DimensionId
dimId = mkId 700001


valA, valB :: DimensionValueId
valA = mkId 700011
valB = mkId 700012


deptRoot, deptLeaf, deptLeaf2 :: DepartmentId
deptRoot = mkId 700101
deptLeaf = mkId 700102
deptLeaf2 = mkId 700103


office1 :: OfficeId
office1 = mkId 700201


recId :: RecurringId
recId = mkId 700301


offices :: Office.OfficeState
offices =
    foldl'
        Office.applyEvent
        emptyOffices
        [ Office.OfficeRegistered
            office1
            (OfficeInput "大阪支店" (OfficeAddress Nothing ("大阪市" :| [])) (day 2026 4 1))
            True
        ]


ctxM :: LedgerState -> ManagementContext
ctxM ledger =
    ManagementContext {
        managementOffices = offices
        , managementLedger = ledger
        , managementTemplates = emptyJournalTemplates
        , managementPeriodOf = findPeriodOf ctx
        }


runM :: LedgerState -> [ManagementCommand] -> ManagementState
runM ledger = foldl' step emptyManagement
    where
        step state cmd =
            either
                (error . ("management fixture rejected: " <>) . show)
                (foldl' applyEvent state)
                (decide (ctxM ledger) cmd state)


baseCommands :: [ManagementCommand]
baseCommands =
    [ RegisterDimension dimId "製品"
    , AddDimensionValue dimId (DimensionValue valA "A" "製品A" (day 2026 4 1) Nothing)
    , AddDimensionValue dimId (DimensionValue valB "B" "製品B" (day 2027 4 1) Nothing)
    , RegisterDepartment deptRoot (DepartmentInput "HQ" "営業本部" (day 2026 4 1))
    , RegisterDepartment deptLeaf (DepartmentInput "D1" "第一営業部" (day 2026 4 1))
    , RegisterDepartment deptLeaf2 (DepartmentInput "D2" "第二営業部" (day 2026 4 1))
    , AdoptHierarchyVersion
        (day 2026 4 1)
        [(deptRoot, Nothing), (deptLeaf, Just deptRoot), (deptLeaf2, Just deptRoot)]
        why
    ]


baseState :: ManagementState
baseState = runM emptyLedger baseCommands


tagsA :: LineTags
tagsA = LineTags (Just office1) (Just deptLeaf) (Map.singleton dimId valA) Nothing


taggedLine :: AccountId -> Side -> Integer -> LineTags -> LineInput
taggedLine a s n t = (line a s n) {liTags = t}


postedTagged :: LedgerState
postedTagged =
    givenWith
        (ctxWithManagement baseState offices stdChart)
        [ CreateDraft
            (eid 1)
            ( draft
                (day 2027 2 10)
                "売上"
                [taggedLine bank Debit 1000 tagsA, taggedLine sales Credit 1000 tagsA]
            )
        , Post (eid 1) []
        , CreateDraft
            (eid 2)
            (draft (day 2027 2 11) "未割当" [line bank Debit 500, line sales Credit 500])
        , Post (eid 2) []
        ]


range2027 :: DateRange
range2027 = assured (mkDateRange (day 2027 1 1) (day 2027 12 31))


spec :: Spec
spec = do
    describe "MG1 分析軸の集計" $ do
        it "MG1 軸ごとの合計（未割当含む）は勘定科目の残高に等しい" $ do
            let
                view = dimensionView baseState postedTagged range2027 (CustomAxis dimId)
            dvReconciles view `shouldBe` True
            dvTotal view `shouldBe` dvLedgerTotal view
            dvRows view
                `shouldContain` [(CustomKey dimId valA, 0, [LineId (eid 1) 1, LineId (eid 1) 2])]
            -- 借方正の符号付き合計：売上科目だけ見ると -1500
            let
                salesView =
                    dimensionViewForAccount baseState postedTagged range2027 (CustomAxis dimId) sales
            dvTotal salesView `shouldBe` (-1500)
            map (\(k, n, _) -> (k, n)) (dvRows salesView)
                `shouldMatchList` [(CustomKey dimId valA, -1000), (UnassignedKey, -500)]

        it "MG1 性質：割当のある明細とない明細を混ぜても合計が一致する" $
            checkCoverage $
                forAll (choose (1, 100000 :: Integer)) $ \n ->
                    forAll (choose (1, 100000 :: Integer)) $ \m ->
                        cover 30 (n > m) "tagged larger"
                            $ cover 30 (n < m) "untagged larger"
                            $ let
                                ledger =
                                    givenWith
                                        (ctxWithManagement baseState offices stdChart)
                                        [ CreateDraft
                                            (eid 1)
                                            ( draft
                                                (day 2027 2 10)
                                                "a"
                                                [ taggedLine bank Debit n tagsA
                                                , taggedLine sales Credit n tagsA
                                                ]
                                            )
                                        , Post (eid 1) []
                                        , CreateDraft
                                            (eid 2)
                                            (draft (day 2027 2 11) "b" [line bank Debit m, line sales Credit m])
                                        , Post (eid 2) []
                                        ]
                                view =
                                    dimensionViewForAccount
                                        baseState
                                        ledger
                                        range2027
                                        DepartmentAxis
                                        sales
                              in
                                dvReconciles view && dvTotal view == negate (n + m)

    describe "MG2 必須の軸" $ do
        it "MG2 Required の軸が欠けた明細は転記できない" $ do
            let
                chart =
                    either
                        (error . show)
                        (Account.applyEvent stdChart)
                        ( Account.decide
                            (const (AccountUsage True False))
                            (SetAxisRequirement sales (CustomAxis dimId) AxisRequired why)
                            stdChart
                        )
                ledger =
                    givenWith
                        (ctxWithManagement baseState offices chart)
                        [ CreateDraft
                            (eid 1)
                            (draft (day 2027 2 10) "x" [line bank Debit 100, line sales Credit 100])
                        ]
            Journal.decide
                (ctxWithManagement baseState offices chart)
                (Post (eid 1) [])
                ledger
                `shouldRejectWith` RequiredAxisMissing 2 (CustomAxis dimId)

        it "MG2 NotUsed の軸に割り当てた明細は転記できない" $ do
            let
                chart =
                    either
                        (error . show)
                        (Account.applyEvent stdChart)
                        ( Account.decide
                            (const (AccountUsage True False))
                            (SetAxisRequirement sales DepartmentAxis AxisNotUsed why)
                            stdChart
                        )
                ledger =
                    givenWith
                        (ctxWithManagement baseState offices chart)
                        [ CreateDraft
                            (eid 1)
                            ( draft
                                (day 2027 2 10)
                                "x"
                                [line bank Debit 100, taggedLine sales Credit 100 tagsA]
                            )
                        ]
            Journal.decide
                (ctxWithManagement baseState offices chart)
                (Post (eid 1) [])
                ledger
                `shouldRejectWith` AxisNotUsedOnLine 2 DepartmentAxis

    describe "MG3 値の有効期間と停止" $ do
        it "MG3 会計日に有効でない値は転記できない（境界日は有効）" $ do
            let
                earlyTags = tagsA {tagCustom = Map.singleton dimId valB}
                ledger =
                    givenWith
                        (ctxWithManagement baseState offices stdChart)
                        [ CreateDraft
                            (eid 1)
                            ( draft
                                (day 2027 3 31)
                                "x"
                                [ taggedLine bank Debit 100 earlyTags
                                , taggedLine sales Credit 100 earlyTags
                                ]
                            )
                        ]
            Journal.decide (ctxWithManagement baseState offices stdChart) (Post (eid 1) []) ledger
                `shouldRejectWith` DimensionValueUnavailable 1 dimId valB
            -- validFrom 当日は有効
            let
                ok =
                    givenWith
                        (ctxWithManagement baseState offices stdChart)
                        [ CreateDraft
                            (eid 1)
                            ( draft
                                (day 2027 4 1)
                                "x"
                                [ taggedLine bank Debit 100 earlyTags
                                , taggedLine sales Credit 100 earlyTags
                                ]
                            )
                        , Post (eid 1) []
                        ]
            length (findPostedEntries ok) `shouldBe` 1

        it "MG3 使用停止した軸の値は新規転記に使えないが過去の割当は解決できる" $ do
            let
                stopped = runM postedTagged (baseCommands <> [DeactivateDimension dimId why])
                view = dimensionViewForAccount stopped postedTagged range2027 (CustomAxis dimId) sales
            dvReconciles view `shouldBe` True
            map (\(k, n, _) -> (k, n)) (dvRows view)
                `shouldContain` [(CustomKey dimId valA, -1000)]

    describe "MG4 割当の変更" $ do
        it "MG4 再分類は金額・科目を変えず、変更前と理由を残す" $ do
            let
                newTags = tagsA {tagDepartment = Just deptLeaf2}
                state' =
                    either
                        (error . show)
                        (foldl' applyEvent baseState)
                        ( decide
                            (ctxM postedTagged)
                            (ReassignLineTags (eid 1) 2 newTags (reason "付替え"))
                            baseState
                        )
                view = dimensionViewForAccount state' postedTagged range2027 DepartmentAxis sales
            map (\(k, n, _) -> (k, n)) (dvRows view)
                `shouldContain` [(DepartmentKey deptLeaf2, -1000)]
            dvLedgerTotal view `shouldBe` (-1500)
            case dvHistory view of
                [h] -> do
                    tagBefore h `shouldBe` tagsA
                    tagAfter h `shouldBe` newTags
                other -> expectationFailure ("history: " <> show other)

        it "MG4 下書き・存在しない明細の再分類は拒否する" $ do
            decide (ctxM postedTagged) (ReassignLineTags (eid 99) 1 tagsA why) baseState
                `shouldSatisfy` isLeft'
            decide (ctxM postedTagged) (ReassignLineTags (eid 1) 99 tagsA why) baseState
                `shouldSatisfy` isLeft'

    describe "MG5 財務報告への不干渉" $ do
        it "MG5 割当の有無で科目残高は変わらない" $ do
            deriveNetByAccount postedTagged
                `shouldBe` Map.fromList [(bank, 1500), (sales, -1500)]

    describe "MG6〜MG8 部門階層" $ do
        it "finds a department by its code or name, ignoring surrounding spaces, closed or not" $ do
            let
                closedState = runM emptyLedger (baseCommands <> [CloseDepartment deptLeaf2 (day 2027 3 31) why])
                foundIn state name = map departmentId (findDepartmentsKnownAs name state)
            foundIn baseState " D1 " `shouldBe` [deptLeaf]
            foundIn baseState "第一営業部　" `shouldBe` [deptLeaf]
            foundIn closedState "D2" `shouldBe` [deptLeaf2]
            foundIn baseState "営業" `shouldBe` []
            foundIn baseState "" `shouldBe` []
        it "returns every department that answers to the name, so that the caller cannot pick one by chance" $ do
            let
                shared =
                    runM
                        emptyLedger
                        (baseCommands <> [RegisterDepartment (mkId 700104) (DepartmentInput "D4" "D1" (day 2026 4 1))])
            map departmentId (findDepartmentsKnownAs "D1" shared) `shouldBe` [deptLeaf, mkId 700104]

        it "MG6 循環する階層は拒否する" $ do
            decide
                (ctxM emptyLedger)
                ( AdoptHierarchyVersion
                    (day 2027 4 1)
                    [(deptRoot, Just deptLeaf), (deptLeaf, Just deptRoot)]
                    why
                )
                baseState
                `shouldSatisfy` isLeft'

        it "MG6 未登録の部門・重複を含む階層は拒否する" $ do
            decide
                (ctxM emptyLedger)
                (AdoptHierarchyVersion (day 2027 4 1) [(mkId 799999, Nothing)] why)
                baseState
                `shouldSatisfy` isLeft'
            decide
                (ctxM emptyLedger)
                ( AdoptHierarchyVersion
                    (day 2027 4 1)
                    [(deptLeaf, Just deptRoot), (deptLeaf, Nothing)]
                    why
                )
                baseState
                `shouldSatisfy` isLeft'

        it "MG7 末端でない部門への割当は転記できない" $ do
            let
                rootTags = tagsA {tagDepartment = Just deptRoot}
                ledger =
                    givenWith
                        (ctxWithManagement baseState offices stdChart)
                        [ CreateDraft
                            (eid 1)
                            ( draft
                                (day 2027 2 10)
                                "x"
                                [ taggedLine bank Debit 100 rootTags
                                , taggedLine sales Credit 100 rootTags
                                ]
                            )
                        ]
            Journal.decide (ctxWithManagement baseState offices stdChart) (Post (eid 1) []) ledger
                `shouldRejectWith` DepartmentUnavailableOnLine 1 deptRoot

        it "MG8 上位部門は配下の合計で、全部門＋未割当は残高に一致する" $ do
            let
                view =
                    departmentRollupView baseState postedTagged range2027 HierarchyAsOfDate sales
            deptReconciles view `shouldBe` True
            deptRollupRows view `shouldContain` [(Just deptRoot, -1000)]
            deptRollupRows view `shouldContain` [(Nothing, -500)]

        it "MG8 現在の階層で組み替えた集計は版を明示する" $ do
            let
                state' =
                    runM
                        postedTagged
                        ( baseCommands
                            <> [ AdoptHierarchyVersion
                                    (day 2027 4 1)
                                    [(deptRoot, Nothing), (deptLeaf, Nothing), (deptLeaf2, Just deptRoot)]
                                    why
                               ]
                        )
                restated =
                    departmentRollupView
                        state'
                        postedTagged
                        range2027
                        (HierarchyRestated (day 2027 4 1))
                        sales
            deptRestated restated `shouldBe` Just (day 2027 4 1)
            deptRollupRows restated `shouldContain` [(Just deptRoot, 0)]

        it "拠点×部門の組合せ集計も残高に一致する" $ do
            let
                rows = officeDepartmentView baseState postedTagged range2027 sales
            sum (map snd rows) `shouldBe` (-1500)
            rows `shouldContain` [((Just office1, Just deptLeaf), -1000)]

    describe "MG9・MG10 定期取引" $ do
        let
            rentInput =
                RecurringInput {
                    riDescription = "家賃"
                    , riTemplate =
                        Right
                            ( TemplateLine supplies Nothing Nothing Debit (Just (pos 100000))
                                :| [TemplateLine bank Nothing Nothing Credit (Just (pos 100000))]
                            )
                    , riSchedule = Monthly EndOfMonth
                    , riAmounts = []
                    , riStartsOn = day 2027 1 1
                    , riEndsOn = Just (day 2027 12 31)
                    }
            rentState =
                runM emptyLedger (baseCommands <> [RegisterRecurring recId rentInput])
            rent = assured (findRecurring recId rentState)

        it "発生回は月末に寄せ、存在しない日はその月の末日になる" $ do
            map occurrenceDay (occurrences rent (assured (mkDateRange (day 2027 1 1) (day 2027 3 31))))
                `shouldBe` [day 2027 1 31, day 2027 2 28, day 2027 3 31]
            let
                day31 =
                    rentInput {riSchedule = Monthly (MonthDay 31)}
                state31 = runM emptyLedger [RegisterRecurring recId day31]
                rec31 = assured (findRecurring recId state31)
            map occurrenceDay (occurrences rec31 (assured (mkDateRange (day 2027 2 1) (day 2027 2 28))))
                `shouldBe` [day 2027 2 28]

        it "MG9 発生回の下書きは確定せず、同じ発生回の二重の下書き・確定を防ぐ" $ do
            let
                occ = Occurrence recId (day 2027 2 28)
                drafted =
                    either
                        (error . show)
                        id
                        (draftRecurrence (ctxM emptyLedger) (eid 10) occ [] rentState)
                ledger1 = Journal.applyEvent emptyLedger drafted
            case drafted of
                JournalDrafted e -> do
                    entryStatus e `shouldBe` Draft
                    origin e `shouldBe` FromRecurrence occ
                other -> expectationFailure (show other)
            -- 既に下書きがある発生回はもう作らない
            draftRecurrence (ctxM ledger1) (eid 11) occ [] rentState `shouldSatisfy` isLeft'
            -- 転記後も作らない（転記キーでも防ぐ）
            let
                ledger2 =
                    foldl'
                        Journal.applyEvent
                        ledger1
                        ( either
                            (error . show)
                            id
                            ( Journal.decide
                                (ctxWithManagement rentState offices stdChart)
                                (Post (eid 10) [])
                                ledger1
                            )
                        )
            draftRecurrence (ctxM ledger2) (eid 12) occ [] rentState `shouldSatisfy` isLeft'

        it "金額の履歴は適用開始日以降の発生回に効く" $ do
            let
                state' =
                    either
                        (error . show)
                        (foldl' applyEvent rentState)
                        ( decide
                            (ctxM emptyLedger)
                            ( ChangeRecurringAmount
                                recId
                                (day 2027 4 1)
                                [(1, pos 110000), (2, pos 110000)]
                                why
                            )
                            rentState
                        )
                drafted =
                    either
                        (error . show)
                        id
                        ( draftRecurrence
                            (ctxM emptyLedger)
                            (eid 20)
                            (Occurrence recId (day 2027 4 30))
                            []
                            state'
                        )
            case drafted of
                JournalDrafted e -> debitTotal e `shouldBe` 110000
                other -> expectationFailure (show other)

        it "MG10 定期取引の停止は確定済み仕訳を変えず、新しい下書きを作らない" $ do
            let
                stopped =
                    either
                        (error . show)
                        (foldl' applyEvent rentState)
                        (decide (ctxM postedTagged) (StopRecurring recId (day 2027 3 31) why) rentState)
            draftRecurrence (ctxM emptyLedger) (eid 30) (Occurrence recId (day 2027 3 31)) [] stopped
                `shouldBe` Left [OccurrenceAfterStop (Occurrence recId (day 2027 3 31)) (day 2027 3 31)]
            -- 止めた日より前の回は、止めた後も処理できる
            draftRecurrence (ctxM emptyLedger) (eid 30) (Occurrence recId (day 2027 2 28)) [] stopped
                `shouldSatisfy` isRight
            map occurrenceDay (unprocessedOccurrences (day 2027 6 30) stopped emptyLedger)
                `shouldBe` [day 2027 1 31, day 2027 2 28]
            deriveNetByAccount postedTagged `shouldBe` Map.fromList [(bank, 1500), (sales, -1500)]

        it "未処理の発生回を一覧でき、証憑未確認を示す" $ do
            let
                views = recurringView (day 2027 3 15) (ctxM emptyLedger) rentState emptyEvidenceState
                unprocessed =
                    [ occurrenceDay (rovOccurrence v)
                    | v <- views
                    , rovStatus v == Unprocessed
                    ]
            unprocessed `shouldBe` [day 2027 1 31, day 2027 2 28]
            map rovEvidence views `shouldSatisfy` all isNothing
            unprocessedOccurrences (day 2027 3 15) rentState emptyLedger
                `shouldBe` [Occurrence recId (day 2027 1 31), Occurrence recId (day 2027 2 28)]
            -- 発生日の当日から未処理とする
            length (unprocessedOccurrences (day 2027 3 31) rentState emptyLedger) `shouldBe` 3
            length (unprocessedOccurrences (day 2027 3 30) rentState emptyLedger) `shouldBe` 2

        it "FR-MGT-003 期日の来た回を、下書きにできる回と、額がなくて作れない回に理由付きで分ける" $ do
            let
                powerId = mkId 951
                power =
                    rentInput {
                        riDescription = "電気代"
                        , riTemplate =
                            Right
                                ( TemplateLine supplies Nothing Nothing Debit Nothing
                                    :| [TemplateLine bank Nothing Nothing Credit Nothing]
                                )
                        }
                state' =
                    runM
                        emptyLedger
                        (baseCommands <> [RegisterRecurring recId rentInput, RegisterRecurring powerId power])
                due through ledger = dueOccurrences (ctxM ledger) (map eid [60 ..]) through state'
                first' = Occurrence recId (day 2027 1 31)
                now = due (day 2027 2 27) emptyLedger
                alreadyDrafted =
                    either
                        (error . show)
                        (Journal.applyEvent emptyLedger)
                        (draftRecurrence (ctxM emptyLedger) (eid 10) first' [] state')
            map snd (draftable now) `shouldBe` [first']
            notDraftable now
                `shouldBe` [(Occurrence powerId (day 2027 1 31), [MissingTemplateAmount 1, MissingTemplateAmount 2])]
            due (day 2027 1 30) emptyLedger `shouldBe` DueDrafts [] []
            map snd (draftable (due (day 2027 2 27) alreadyDrafted)) `shouldBe` []

        it "MG9 FR-MGT-003 取り消した仕訳の回は未処理に戻り、訂正した仕訳の回は訂正後の仕訳を示す" $ do
            let
                occ = Occurrence recId (day 2027 2 28)
                journalContext = ctxWithManagement rentState offices stdChart
                run =
                    foldl'
                        (\ledger c -> foldl' Journal.applyEvent ledger (decided (Journal.decide journalContext c ledger)))
                decided :: Show e => Either e a -> a
                decided = either (error . show) id
                confirmed =
                    run
                        ( Journal.applyEvent
                            emptyLedger
                            (decided (draftRecurrence (ctxM emptyLedger) (eid 10) occ [] rentState))
                        )
                        [Post (eid 10) []]
                statusIn ledger =
                    [ (rovStatus v, rovEvidence v)
                    | v <- recurringView (day 2027 3 15) (ctxM ledger) rentState emptyEvidenceState
                    , rovOccurrence v == occ
                    ]
                reversed = run confirmed [Reverse (eid 10) (eid 11) (day 2027 2 28) why]
                corrected =
                    run
                        confirmed
                        [ Correct
                            [eid 11]
                            (eid 12)
                            (draft (day 2027 2 28) "家賃" [line supplies Debit 90000, line bank Credit 90000]) {
                                diOrigin = CorrectionOf (eid 10) why (NE.singleton (mkId 77))
                                }
                        ]
            statusIn confirmed `shouldBe` [(PostedOccurrence (eid 10), Just NoEvidence)]
            statusIn reversed `shouldBe` [(Unprocessed, Nothing)]
            draftRecurrence (ctxM reversed) (eid 20) occ [] rentState `shouldSatisfy` isRight
            statusIn corrected `shouldBe` [(PostedOccurrence (eid 12), Just NoEvidence)]
            draftRecurrence (ctxM corrected) (eid 20) occ [] rentState
                `shouldBe` Left [OccurrenceAlreadyDrafted occ (eid 12)]

        it "FR-MGT-003 額が毎回違う取引は、下書きのときにその回の金額を渡す" $ do
            let
                power =
                    rentInput {
                        riDescription = "電気代"
                        , riTemplate =
                            Right
                                ( TemplateLine supplies Nothing Nothing Debit Nothing
                                    :| [TemplateLine bank Nothing Nothing Credit Nothing]
                                )
                        }
                repriced input = input {riAmounts = [(riStartsOn input, [(1, pos 100), (2, pos 100)])]}
                state' = runM emptyLedger (baseCommands <> [RegisterRecurring recId power])
                attempt amounts =
                    draftRecurrence (ctxM emptyLedger) (eid 10) (Occurrence recId (day 2027 1 31)) amounts state'
            attempt [] `shouldBe` Left [MissingTemplateAmount 1, MissingTemplateAmount 2]
            attempt [(1, pos 5000)] `shouldBe` Left [MissingTemplateAmount 2]
            attempt [(1, pos 5000), (2, pos 4000)] `shouldBe` Left [RecurringAmountsUnbalanced (day 2027 1 31)]
            attempt [(1, pos 5000), (3, pos 5000)] `shouldBe` Left [RecurringLineUnknown 3]
            attempt [(1, pos 5000), (1, pos 4000)] `shouldBe` Left [RecurringLineDuplicated 1]
            case attempt [(1, pos 5000), (2, pos 5000)] of
                Right (JournalDrafted e) -> debitTotal e `shouldBe` 5000
                other -> expectationFailure (show other)
            -- 金額の履歴がある取引でも、その回に渡した金額が優先される
            case draftRecurrence
                (ctxM emptyLedger)
                (eid 10)
                (Occurrence recId (day 2027 1 31))
                [(1, pos 7000), (2, pos 7000)]
                (runM emptyLedger (baseCommands <> [RegisterRecurring recId (repriced power)])) of
                Right (JournalDrafted e) -> debitTotal e `shouldBe` 7000
                other -> expectationFailure (show other)

        it "FR-MGT-003 貸借の合わない金額・ない明細の金額・片側だけの明細は、登録と変更の時点で拒否する" $ do
            let
                register input = decide (ctxM emptyLedger) (RegisterRecurring recId input) emptyManagement
                change amounts = decide (ctxM emptyLedger) (ChangeRecurringAmount recId (day 2027 4 1) amounts why) rentState
            register rentInput {riAmounts = [(day 2027 4 1, [(1, pos 110000)])]}
                `shouldBe` Left [RecurringAmountsUnbalanced (day 2027 4 1)]
            register
                rentInput {riTemplate = Right (TemplateLine supplies Nothing Nothing Debit (Just (pos 1)) :| [])}
                `shouldBe` Left [RecurringAmountsUnbalanced (day 2027 1 1), RecurringOneSided]
            change [(1, pos 110000)] `shouldBe` Left [RecurringAmountsUnbalanced (day 2027 4 1)]
            change [(3, pos 110000)] `shouldBe` Left [RecurringLineUnknown 3]
            change [(1, pos 110000), (2, pos 110000)] `shouldSatisfy` isRight

        it "不正な定期取引（開始>終了・空の明細番号・重複ID）は拒否する" $ do
            decide
                (ctxM emptyLedger)
                (RegisterRecurring recId rentInput {riEndsOn = Just (day 2026 12 31)})
                emptyManagement
                `shouldSatisfy` isLeft'
            decide (ctxM emptyLedger) (RegisterRecurring recId rentInput) rentState
                `shouldSatisfy` isLeft'

    describe "MG11〜MG13 逆仕訳の予定" $ do
        let
            accrual =
                ( draft
                    (day 2027 3 31)
                    "未払費用の見越"
                    [line supplies Debit 30000, line payable Credit 30000]
                ) {
                    diReversal = Just (ReversalPlan (day 2027 4 1))
                    }
            ledgerAccrual =
                givenWith
                    (ctxWithManagement baseState offices stdChart)
                    [CreateDraft (eid 40) accrual, Post (eid 40) []]
            -- 取崩しの下書き（41）を作り、続けて仕訳の操作をした台帳
            withTakedown commands =
                let
                    step ledger c =
                        either
                            (error . show)
                            (foldl' Journal.applyEvent ledger)
                            (Journal.decide (ctxWithManagement baseState offices stdChart) c ledger)
                    takedown =
                        either (error . show) id $
                            draftScheduledReversal (ctxM ledgerAccrual) (eid 41) (eid 40) (day 2027 4 1) baseState
                in
                    (foldl' step (Journal.applyEvent ledgerAccrual takedown) commands, step)

        it "MG12 取崩しの下書きは全明細の貸借を反転し、会計日は reverseOn、確定しない" $ do
            let
                drafted =
                    either
                        (error . show)
                        id
                        ( draftScheduledReversal
                            (ctxM ledgerAccrual)
                            (eid 41)
                            (eid 40)
                            (day 2027 4 1)
                            baseState
                        )
            case drafted of
                JournalDrafted e -> do
                    entryStatus e `shouldBe` Draft
                    accountingDate e `shouldBe` day 2027 4 1
                    origin e `shouldBe` ScheduledReversalOf (eid 40)
                    map (\l -> (lineAccount l, lineSide l)) (journalLines e)
                        `shouldBe` [(supplies, Credit), (payable, Debit)]
                other -> expectationFailure (show other)

        it "MG11 同じ仕訳の取崩しは二重に作らない（下書き・確定のどちらでも）" $ do
            let
                drafted =
                    either
                        (error . show)
                        id
                        ( draftScheduledReversal
                            (ctxM ledgerAccrual)
                            (eid 41)
                            (eid 40)
                            (day 2027 4 1)
                            baseState
                        )
                ledger1 = Journal.applyEvent ledgerAccrual drafted
            draftScheduledReversal (ctxM ledger1) (eid 42) (eid 40) (day 2027 4 2) baseState
                `shouldSatisfy` isLeft'
            let
                journalContext = ctxWithManagement baseState offices stdChart
                step ledger c =
                    either (error . show) (foldl' Journal.applyEvent ledger) (Journal.decide journalContext c ledger)
                confirmed = step ledger1 (Post (eid 41) [])
                reversed = step confirmed (Reverse (eid 41) (eid 43) (day 2027 4 1) why)
            draftScheduledReversal (ctxM confirmed) (eid 42) (eid 40) (day 2027 4 2) baseState
                `shouldSatisfy` isLeft'
            -- 取り消した取崩しは、作り直せる
            draftScheduledReversal (ctxM reversed) (eid 42) (eid 40) (day 2027 4 2) baseState
                `shouldSatisfy` isRight

        it "到来前・予定のない仕訳の取崩しは作らない" $ do
            draftScheduledReversal (ctxM ledgerAccrual) (eid 41) (eid 40) (day 2027 3 31) baseState
                `shouldSatisfy` isLeft'
            draftScheduledReversal (ctxM postedTagged) (eid 41) (eid 1) (day 2027 4 1) baseState
                `shouldSatisfy` isLeft'

        it "MG13 取りやめた予定は取崩しを作らず、状態が Withdrawn になる" $ do
            let
                withdrawn =
                    foldl'
                        applyEvent
                        baseState
                        (reversalWithdrawalsFor ledgerAccrual baseState [eid 40] (reason "取消のため"))
            draftScheduledReversal (ctxM ledgerAccrual) (eid 41) (eid 40) (day 2027 4 1) withdrawn
                `shouldSatisfy` isLeft'
            map rpvStatus (reversalView (day 2027 4 2) withdrawn ledgerAccrual)
                `shouldBe` [ReversalCalledOff (Just (reason "取消のため")) Nothing]

        it "MG12 FR-MGT-004 取崩しの日は、仕訳の日より後でなければならない" $ do
            let
                journalContext = ctxWithManagement baseState offices stdChart
                on d = accrual {diReversal = Just (ReversalPlan d)}
                create d = Journal.decide journalContext (CreateDraft (eid 40) (on d)) emptyLedger
                drafted = foldl' Journal.applyEvent emptyLedger (either (error . show) id (create (day 2027 4 1)))
            create (day 2027 3 31) `shouldBe` Left [ReversalPlanNotAfterEntry (day 2027 3 31) (day 2027 3 31)]
            create (day 2027 4 1) `shouldSatisfy` isRight
            -- 日付を後から動かしても同じ
            Journal.decide journalContext (EditHeader (eid 40) (day 2027 4 1) "見越") drafted
                `shouldBe` Left [ReversalPlanNotAfterEntry (day 2027 4 1) (day 2027 4 1)]
            Journal.decide journalContext (EditHeader (eid 40) (day 2027 3 30) "見越") drafted
                `shouldSatisfy` isRight

        it "MG13 FR-MGT-004 取崩しを確定した仕訳は、取崩しを取り消すまで取り消せない" $ do
            let
                (confirmed, step) = withTakedown [Post (eid 41) []]
                undo i new = Reverse (eid i) (eid new) (day 2027 4 1) why
                refusal = Left [HasScheduledReversal (eid 40) (eid 41)]
                correction = Correct [eid 45] (eid 46) accrual {diOrigin = CorrectionOf (eid 40) why (decisionId 1 :| [])}
                run' = Journal.decide (ctxWithManagement baseState offices stdChart)
            run' (undo 40 44) confirmed `shouldBe` refusal
            run' correction confirmed `shouldSatisfy` \case
                Left errors -> HasScheduledReversal (eid 40) (eid 41) `elem` errors
                Right _ -> False
            run' (undo 40 44) (step confirmed (undo 41 43)) `shouldSatisfy` isRight

        it "MG13 FR-MGT-004 元の仕訳を取り消した後や予定を取りやめた後に、取崩しの下書きは確定できない" $ do
            let
                (drafted, step) = withTakedown []
                reversed = step drafted (Reverse (eid 40) (eid 44) (day 2027 4 1) why)
                withdrawn = foldl' applyEvent baseState (reversalWithdrawalsFor drafted baseState [eid 40] why)
                post state = Journal.decide (ctxWithManagement state offices stdChart) (Post (eid 41) [])
            post baseState drafted `shouldSatisfy` isRight
            post baseState reversed `shouldBe` Left [ScheduledReversalObsolete (eid 40)]
            post withdrawn drafted `shouldBe` Left [ScheduledReversalObsolete (eid 40)]

        it "MG12 FR-MGT-004 金額や日付を変えた取崩しの下書きは確定できない" $ do
            let
                (drafted, step) = withTakedown []
                post = Journal.decide (ctxWithManagement baseState offices stdChart) (Post (eid 41) [])
                smaller =
                    foldl'
                        step
                        drafted
                        [EditLine (eid 41) 1 (line supplies Credit 1), EditLine (eid 41) 2 (line payable Debit 1)]
            post smaller `shouldBe` Left [ScheduledReversalDiffers (eid 40)]
            post (step drafted (EditHeader (eid 41) (day 2027 4 2) "取崩し"))
                `shouldBe` Left [ScheduledReversalDiffers (eid 40)]
            -- 摘要だけなら変えてよい
            post (step drafted (EditHeader (eid 41) (day 2027 4 1) "取崩し")) `shouldSatisfy` isRight

        it "予定の状態と未処理（期首を過ぎて未確定）を示す" $ do
            let
                views = reversalView (day 2027 4 2) baseState ledgerAccrual
                early = reversalView (day 2027 3 31) baseState ledgerAccrual
                (drafted, step) = withTakedown []
                settled ledger = [(rpvStatus v, isUnsettled v) | v <- reversalView (day 2027 4 2) baseState ledger]
            map (\v -> (rpvStatus v, isUnsettled v)) views `shouldBe` [(ReversalDue, True)]
            map (\v -> (rpvStatus v, isUnsettled v)) early `shouldBe` [(ReversalUpcoming, False)]
            -- 下書きのままでは、まだ処理が終わっていない
            settled drafted `shouldBe` [(ReversalDrafted (eid 41), True)]
            settled (step drafted (Post (eid 41) [])) `shouldBe` [(ReversalPosted (eid 41), False)]
            -- 元の仕訳を取り消したのに、下書きが残っている
            settled (step drafted (Reverse (eid 40) (eid 44) (day 2027 4 1) why))
                `shouldBe` [(ReversalCalledOff Nothing (Just (eid 41)), True)]
            unprocessedReversals (day 2027 4 1) baseState ledgerAccrual `shouldBe` [(eid 40, day 2027 4 1)]
            unprocessedReversals (day 2027 3 31) baseState ledgerAccrual `shouldBe` []
            unprocessedReversals (day 2027 4 1) baseState drafted `shouldBe` []

        it "MG13 FR-MGT-004 予定だけを理由とともに取りやめられ、取崩しがあれば先にそれを片付ける" $ do
            let
                withdraw i state ledger = decide (ctxM ledger) (WithdrawReversal i why) state
                (drafted, _) = withTakedown []
            withdraw (eid 40) baseState ledgerAccrual `shouldBe` Right [ReversalWithdrawn (eid 40) why]
            withdraw (eid 40) (applyEvent baseState (ReversalWithdrawn (eid 40) why)) ledgerAccrual
                `shouldBe` Left [ReversalAlreadyWithdrawn (eid 40)]
            withdraw (eid 40) baseState drafted `shouldBe` Left [ReversalAlreadyDrafted (eid 40) (eid 41)]
            withdraw (eid 1) baseState postedTagged `shouldBe` Left [ReversalPlanMissing (eid 1)]
            withdraw (eid 99) baseState ledgerAccrual `shouldBe` Left [ReversalEntryNotFound (eid 99)]


isLeft' :: Either a b -> Bool
isLeft' (Left _) = True
isLeft' (Right _) = False
