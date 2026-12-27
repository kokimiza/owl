-- | 取引先・拠点・仕訳辞書と管理会計の記録の、並べ方を変えて試す記録（FR-EYR-118）。
module ManagementSteps
    ( managementBook
    , managementCommands
    , hasOccurrence
    , hasTakedown
    , hasReassignment
    , hasReversal
    )
where

import Control.Monad (foldM)
import Data.Bifunctor (first)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict (Map)
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import Data.Time.Calendar (Day, fromGregorian)
import Domain.Book
import Domain.Book.Account (AccountCommand (..), Side (..))
import Domain.Book.Step (Judged (..))
import Domain.Event (DomainEvent (..))
import Domain.Ledger.Journal (DraftInput (..), Origin (..), ReversalPlan (..))
import Domain.Management hiding (applyEvent, decide)
import Domain.Management.Tags
import Domain.Master.Counterparty
    ( CounterpartyCommand (..)
    , CounterpartyInput (..)
    , CounterpartyRole (..)
    )
import Domain.Master.JournalTemplate
    ( JournalTemplateCommand (..)
    , JournalTemplateInput (..)
    , TemplateLine (..)
    )
import Domain.Master.Office (OfficeAddress (..), OfficeCommand (..), OfficeInput (..))
import Domain.Shared.Money (Currency (..), Money (..))
import Domain.Shared.Reason (mkReason)
import Eyrie (CommitId)
import Test.QuickCheck hiding (Positive)

import Data.Map.Strict qualified as Map
import Domain.Ledger.Journal qualified as Journal
import Domain.Period.FiscalYear qualified as Period

import LedgerSteps
import Steps


-- | 取引先・拠点・辞書・軸・部門・定期取引・予算・配賦が一つ二つずつと、期首に取り崩す仕訳がある帳簿。
managementBook :: Either String (Judged CommitId)
managementBook = do
    base <- ledgerBook
    reason <- first show (mkReason "理由一")
    amount <- maybe (Left "amount") Right (positive 700)
    let
        run judged command = do
            events <- first show (decide command (judgedBook judged))
            pure judged {judgedBook = foldl' applyEvent (judgedBook judged) events}
        recurring template =
            RecurringInput
                "毎月"
                template
                (Monthly EndOfMonth)
                [(start, [(1, amount), (2, amount)])]
                start
                Nothing
                Nothing
    foldM
        run
        base
        ( [ WriteCounterparty (RegisterCounterparty (i' 70) (party "甲社"))
          , WriteOffice (RegisterOffice (i' 32) (site "支店"))
          , WriteOffice (RegisterOffice (i' 33) (site "倉庫"))
          , WriteJournalTemplate (RegisterJournalTemplate (i' 71) (dictionary False))
          ]
            <> map
                WriteManagement
                [ RegisterDimension (i' 72) "製品"
                , AddDimensionValue (i' 72) (value (i' 73) "A")
                , AddDimensionValue (i' 72) (value (i' 74) "B")
                , RegisterDepartment (i' 75) (DepartmentInput "S" "営業" start)
                , RegisterDepartment (i' 76) (DepartmentInput "O" "総務" start)
                , RegisterRecurring (i' 77) (recurring (Right (linesOf False)))
                , RegisterRecurring (i' 78) (recurring (Left (i' 71)))
                , AdoptAllocationVersion (i' 79) (version start AreaBasis)
                ]
            <> posted
                (i' 22)
                (entry reason (fromGregorian 2026 11 10) 7 5 amount) {
                    diReversal = Just (ReversalPlan (fromGregorian 2026 12 1))
                    }
        )


start :: Day
start = fromGregorian 2026 11 1


party :: Text -> CounterpartyInput
party name = CounterpartyInput name Nothing Nothing Nothing Nothing (Supplier :| [])


site :: Text -> OfficeInput
site name = OfficeInput name (OfficeAddress Nothing ("千代田1-1" :| [])) start


value :: DimensionValueId -> Text -> DimensionValue
value i code = DimensionValue i code ("製品" <> code) start Nothing


-- | 借方と貸方の科目を、入れ替えるかどうかで変える。
linesOf :: Bool -> NonEmpty TemplateLine
linesOf swapped = line (if swapped then 6 else 7) Debit :| [line 5 Credit]
    where
        line n side = TemplateLine (i' n) Nothing (Just (i' 70)) side Nothing


dictionary :: Bool -> JournalTemplateInput
dictionary swapped = JournalTemplateInput "辞書" [] "毎月の費用" (linesOf swapped)


version :: Day -> BasisKind -> AllocationVersion
version from basis =
    AllocationVersion
        "配賦"
        from
        (i' 7)
        emptyLineTags
        (emptyLineTags {tagDepartment = Just (i' 75)} :| [emptyLineTags {tagDepartment = Just (i' 76)}])
        basis
        SameLineAllocation


-- | 同じ対象に当たりやすいよう、選択肢を少なくする。
managementCommands :: CommitId -> BookState -> Gen [BookCommand]
managementCommands name state =
    frequency
        [
            ( 2
            , one'
                WriteCounterparty
                ( oneof
                    [ DeactivateCounterparty (i' 70) <$> why
                    , ReactivateCounterparty (i' 70) <$> why
                    , ChangeCounterparty (i' 70) (party "乙社") <$> why
                    , pure (RegisterCounterparty (fresh name) (party "甲社"))
                    ]
                )
            )
        ,
            ( 4
            , one'
                WriteOffice
                ( oneof
                    [ SetPrimaryOffice <$> office <*> why
                    , (\i -> CloseOffice i (fromGregorian 2026 11 30))
                        <$> office
                        <*> oneof [pure Nothing, Just <$> office]
                        <*> why
                    , (\i -> ChangeOffice i (site "倉庫")) <$> office <*> why
                    ]
                )
            )
        ,
            ( 4
            , one'
                WriteJournalTemplate
                ( oneof
                    [ ChangeJournalTemplate (i' 71) . dictionary <$> arbitrary <*> why
                    , DeactivateJournalTemplate (i' 71) <$> why
                    , ReactivateJournalTemplate (i' 71) <$> why
                    , pure (RegisterJournalTemplate (fresh name) (dictionary False))
                    ]
                )
            )
        , (9, one' WriteManagement management)
        ,
            ( 7
            , ( \r day given post -> DraftRecurrence (fresh name) (Occurrence r day) given : [confirm (fresh name) | post]
              )
                <$> elements [i' 77, i' 78]
                <*> elements [fromGregorian 2026 11 30, fromGregorian 2026 12 31]
                <*> oneof [pure [], (\n -> [(1, n), (2, n)]) <$> amount]
                <*> arbitrary
            )
        ,
            ( 5
            , ( \post ->
                    DraftScheduledReversal (fresh name) (i' 22) (fromGregorian 2026 12 1)
                        : [confirm (fresh name) | post]
              )
                <$> arbitrary
            )
        ,
            ( 2
            , (\r -> [WriteJournal (Journal.Reverse (i' 22) (fresh name) (fromGregorian 2026 11 30) r)]) <$> why
            )
        , (4, one' WriteManagement (WithdrawReversal (i' 22) <$> why))
        , (2, one' WriteJournal ((`Journal.Post` []) <$> entryIn))
        , (1, one' WriteJournal (Journal.DiscardDraft <$> entryIn))
        ,
            ( 2
            , ( \r tags n ->
                    posted
                        (fresh name)
                        (tagged tags (entry r (fromGregorian 2026 12 5) 7 5 n))
              )
                <$> why
                <*> tagsIn
                <*> amount
            )
        ,
            ( 1
            , one' WriteAccount (elements [DeactivateAccount, ReactivateAccount] <*> pure (i' 7) <*> why)
            )
        ]
    where
        one' wrap = fmap (pure . wrap)
        confirm i = WriteJournal (Journal.Post i [])
        why = elements (mapMaybe (either (const Nothing) Just . mkReason) ["理由一", "理由二"])
        amount = elements (mapMaybe positive [300, 700])
        office = elements [i' 31, i' 32, i' 33]
        entryIn = elements (fresh name : Journal.findAllEntryIds (bookLedger state))
        from = elements [start, fromGregorian 2026 12 1]
        department = elements [i' 75, i' 76]
        tagsIn =
            elements
                [ emptyLineTags {tagDepartment = Just (i' 75)}
                , emptyLineTags {tagCustom = Map.singleton (i' 72) (i' 73)}
                , emptyLineTags {tagOffice = Just (i' 32)}
                , emptyLineTags
                ]
        tagged tags input = input {diLines = [l {Journal.liTags = tags} | l <- diLines input]}
        year = Period.FiscalYearId "FY2026-11"
        edition r n =
            BudgetEdition
                "予算"
                r
                (Map.singleton (BudgetCellKey (i' 7) (periodKeyOfDay start) emptyLineTags) (Money JPY n))
        management =
            frequency
                [ (1, ChangeDimensionValue (i' 72) <$> elements [value (i' 73) "C", value (i' 74) "C"] <*> why)
                , (1, pure (AddDimensionValue (i' 72) ((value (i' 73) "C") {valueId = fresh name})))
                , (1, DeactivateDimension (i' 72) <$> why)
                , (1, CloseDepartment <$> department <*> elements [start, fromGregorian 2026 11 30] <*> why)
                ,
                    ( 1
                    , elements ["T", "U"] >>= \code -> pure (RegisterDepartment (fresh name) (DepartmentInput code "新設" start))
                    )
                ,
                    ( 1
                    , ( \day r parent -> AdoptHierarchyVersion day (revisedParents day [(i' 76, parent)] (bookManagement state)) r
                      )
                        <$> from
                        <*> why
                        <*> elements [Nothing, Just (i' 75)]
                    )
                ,
                    ( 3
                    , (\i day n -> ChangeRecurringAmount i day [(1, n), (2, n)])
                        <$> elements [i' 77, i' 78]
                        <*> from
                        <*> amount
                        <*> why
                    )
                , (2, StopRecurring <$> elements [i' 77, i' 78] <*> from <*> why)
                , (4, ReassignLineTags (i' 22) <$> elements [1, 2] <*> tagsIn <*> why)
                , (3, (\r n -> RecordBudgetEdition (i' 80) year (edition r n)) <$> why <*> elements [100, 200])
                ,
                    ( 2
                    , (\day basis -> AdoptAllocationVersion (i' 79) (version day basis))
                        <$> elements [fromGregorian 2026 10 1, fromGregorian 2026 12 1]
                        <*> elements [AreaBasis, HeadcountBasis]
                    )
                ]


hasOccurrence, hasTakedown, hasReassignment, hasReversal :: Map CommitId Written -> Bool
hasOccurrence = wroteAny \case
    JournalEvent (Journal.JournalDrafted e) | FromRecurrence _ <- Journal.origin e -> True
    _ -> False
hasTakedown = wroteAny \case
    JournalEvent (Journal.JournalDrafted e) | ScheduledReversalOf _ <- Journal.origin e -> True
    _ -> False
hasReassignment = wroteAny \case ManagementEvent (LineTagsReassigned _) -> True; _ -> False
hasReversal = wroteAny \case
    JournalEvent (Journal.JournalDrafted e) | ReversalOf _ _ <- Journal.origin e -> True
    _ -> False
