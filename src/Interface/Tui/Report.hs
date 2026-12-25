-- | 財務・管理会計の画面のキー
module Interface.Tui.Report
    ( viewingFinance
    , viewingManagement
    )
where

import Brick.Main (halt)
import Brick.Types (EventM)
import Brick.Widgets.Edit (editorText)
import Control.Monad (void)
import Control.Monad.State.Strict (put)
import Data.Foldable
    ( toList
    , traverse_
    )
import Data.Maybe (listToMaybe)

import Data.Text qualified as T
import Graphics.Vty qualified as Vty

import Application.Command.Management.DraftOccurrence (draftOccurrence)
import Application.Command.Management.DraftReversal (draftReversal)
import Application.Port.Management.DraftOccurrence
    ( DraftOccurrenceRequest (..)
    , responseOccurrenceEntry
    )
import Application.Port.Management.DraftReversal (DraftReversalRequest (..), responseReversalEntry)
import Application.Port.Resolve.Reference (displayEntryIn, displayRecurringIn)
import Domain.Book (bookLedger, bookManagement)
import Domain.Ledger.JournalEntry (entryId)
import Domain.Management (budgetEditions, budgetId, findAllBudgets)
import Domain.Management.Tags (Occurrence (..))
import Infrastructure.OpenBook
import Interface.Catalog.Activity (Activity (..))
import Interface.Catalog.Keys (financeKeys, managementKeys)
import Interface.Catalog.Management.Recurring (showDraftMade)
import Interface.Catalog.Management.Reversal (sayDraftMade)
import Interface.Controller.Finance.FinanceList
import Interface.Controller.Management.Budget
    ( ManagementKey (..)
    , ManagementSelection (..)
    , ManagementTab (..)
    , cycleSelection
    , nextManagementTab
    , previousManagementTab
    )
import Interface.Controller.Master.MasterList (moveSelection)
import Interface.Presenter.Failure (labelsFor, presentFailure)
import Interface.Presenter.Finance.FinanceList (FinanceRow (..), FinanceScreen (..))
import Interface.Presenter.Management.Budget (ManagementScreen (..))
import Interface.Presenter.Notice (Notice (..), Tone (..))
import Interface.Tui.Explain
import Interface.Tui.Screen
import Interface.Tui.State
import Interface.Tui.Transit
import Interface.View.Name (Name (..))
import Query.ManagementView
    ( ManagementOptions (..)
    , managementOccurrences
    , managementOptions
    , managementReversals
    , selectedBudget
    )
import Query.RecurringView (rovOccurrence)
import Query.ReversalView (rpvEntry)


-- | 財務画面のキー。
viewingFinance :: Tui -> FinanceTab -> Int -> Vty.Key -> EventM Name Tui ()
viewingFinance t tab row key = void $ dispatch (financeKeys (language t)) key [] \case
    FinanceNextTab -> put t {mode = ViewingFinance (nextFinanceTab tab) 0}
    FinancePreviousTab -> put t {mode = ViewingFinance (previousFinanceTab tab) 0}
    FinanceNext -> put t {mode = ViewingFinance tab (moveSelection count 1 row)}
    FinancePrevious -> put t {mode = ViewingFinance tab (moveSelection count (-1) row)}
    FinancePageNext -> put t {mode = ViewingFinance tab (moveSelection count 10 row)}
    FinancePagePrevious -> put t {mode = ViewingFinance tab (moveSelection count (-10) row)}
    FinanceFilter ->
        put
            t {
                mode =
                    Filtering
                        (FinanceFilterTarget tab row)
                        (editorText FilterField (Just 1) (financeQuery t))
                , notice = Nothing
                }
    FinanceApprove -> case drop row (financeRows screen) of
        r : _
            | Just ref <- financeRef r ->
                put t {mode = Confirming ref (ViewingFinance tab row), notice = Nothing}
        _ -> pure ()
    FinanceExplain -> traverse_ (explain t) (listToMaybe (drop row (financeRows screen)) >>= financeSubject)
    FinanceOpenMaster -> put (openMaster t)
    FinanceOpenManagement -> put (openManagement t)
    FinanceOpenExport -> put (openExport t)
    FinanceHelp -> put t {helpOpen = True}
    FinanceClose -> put t {mode = Browsing, notice = Nothing}
    FinanceQuit -> halt
    where
        screen = finance t tab
        count = length (financeRows screen)


-- | 管理会計画面のキー。
viewingManagement
    :: Tui -> ManagementTab -> Int -> ManagementSelection -> Vty.Key -> EventM Name Tui ()
viewingManagement t tab row selection key =
    void $ dispatch (managementKeys (language t)) key [] \case
        ManagementNextTab -> put t {mode = ViewingManagement (nextManagementTab tab) 0 selection}
        ManagementPreviousTab ->
            put t {mode = ViewingManagement (previousManagementTab tab) 0 selection}
        ManagementNext -> put t {mode = ViewingManagement tab (moveSelection count 1 row) selection}
        ManagementPrevious ->
            put t {mode = ViewingManagement tab (moveSelection count (-1) row) selection}
        ManagementPageNext ->
            put t {mode = ViewingManagement tab (moveSelection count 10 row) selection}
        ManagementPagePrevious ->
            put t {mode = ViewingManagement tab (moveSelection count (-10) row) selection}
        ManagementPeriodNext -> reselect selection {selPeriod = cycleSelection optionsPeriods (selPeriod selection) 1}
        ManagementPeriodPrevious ->
            reselect selection {selPeriod = cycleSelection optionsPeriods (selPeriod selection) (-1)}
        ManagementAccountNext ->
            reselect selection {selAccount = cycleSelection optionsAccounts (selAccount selection) 1}
        ManagementAccountPrevious ->
            reselect selection {selAccount = cycleSelection optionsAccounts (selAccount selection) (-1)}
        ManagementDepartmentNext ->
            reselect selection {selDepartment = cycleSelection optionsDepartments (selDepartment selection) 1}
        ManagementDepartmentPrevious ->
            reselect
                selection {selDepartment = cycleSelection optionsDepartments (selDepartment selection) (-1)}
        ManagementEditionNext ->
            reselect selection {selEdition = cycleSelection editionOptions (selEdition selection) 1}
        ManagementBudgetNext ->
            reselect
                selection {
                    selBudget = cycleSelection budgetOptions (selBudget selection) 1
                    , selEdition = Nothing
                    }
        ManagementMakeDraft -> case tab of
            RecurringTab' ->
                traverse_
                    (draftSelected . rovOccurrence)
                    (listToMaybe (drop row (managementOccurrences (today t) (bookState t))))
            ReversalTab' ->
                traverse_
                    (draftTakedown . rpvEntry)
                    (listToMaybe (drop row (managementReversals (today t) (bookState t))))
            _ -> pure ()
        ManagementOpenMaster -> put (openMaster t)
        ManagementHelp -> put t {helpOpen = True}
        ManagementClose -> put t {mode = ViewingFinance ManagementTab 0, notice = Nothing}
        ManagementQuit -> halt
    where
        screen = management t tab selection
        count = length (msRows screen)
        options = managementOptions (today t) (bookState t)
        optionsPeriods = moPeriods options
        optionsAccounts = map fst (moAccounts options)
        optionsDepartments = map fst (moDepartments options)
        budgets = findAllBudgets (bookManagement (bookState t))
        budgetOptions = map budgetId budgets
        editionOptions =
            foldMap (zipWith const [0 ..] . toList . budgetEditions) (selectedBudget selection (bookState t))
        reselect next = put t {mode = ViewingManagement tab 0 next, notice = Nothing}
        -- 作るのは下書きだけで、確定は仕訳の画面で行う
        draftSelected occurrence =
            let
                shownId = displayRecurringIn (bookManagement (bookState t)) (occurrenceRecurring occurrence)
                request = DraftOccurrenceRequest shownId (occurrenceDay occurrence) []
                made = showDraftMade (language t) (T.show (occurrenceDay occurrence)) . responseOccurrenceEntry
            in
                drafting (\env s -> fmap made <$> draftOccurrence env s request)
        draftTakedown original =
            let
                shownId = displayEntryIn (bookLedger (bookState t)) (entryId original)
                made x = sayDraftMade (language t) (responseReversalEntry x) shownId
            in
                drafting (\env s -> fmap made <$> draftReversal env s (DraftReversalRequest shownId))
        drafting useCase = transit t RecordingTransaction do
            result <- runUseCase (openedBook t) useCase
            pure \current -> case result of
                Right (next, said) ->
                    current {openedBook = next, notice = Just (Notice Succeeded [said])}
                Left err ->
                    current {
                        notice =
                            Just (presentFailure (language current) (labelsFor (bookState current)) err)
                        }
