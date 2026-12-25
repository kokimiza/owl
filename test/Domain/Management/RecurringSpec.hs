-- | 定期取引（設計書 6.24.3、MG9・MG10）のテスト。
module Domain.Management.RecurringSpec (spec) where

import Data.Either (isRight)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (isNothing)
import Test.Hspec

import Data.List.NonEmpty qualified as NE
import Data.Map.Strict qualified as Map

import Domain.Book.Account hiding (applyEvent, decide)
import Domain.Evidence (SubjectEvidenceStatus (..), emptyEvidenceState)
import Domain.Ledger.Journal hiding (applyEvent, decide, management, offices)
import Domain.Management
import Domain.Management.Fixture
import Domain.Management.Tags
import Domain.Master.JournalTemplate (TemplateLine (..))
import Domain.Shared.DateRange (mkDateRange)
import Query.RecurringView
import Support.Fixtures
import Support.LedgerFixtures

import Domain.Ledger.Journal qualified as Journal


spec :: Spec
spec = do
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
                    , riContract = Nothing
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
