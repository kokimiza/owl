-- | 画面の状態から、いま見せる内容を引く
module Interface.Tui.Screen
    ( backMode
    , fillOut
    , shown
    , language
    , bookState
    , journal
    , rows
    , finance
    , management
    , openManagement
    , formKeysOf
    , openExport
    , wizard
    , helpScreenOf
    , explained
    , txIds
    , master
    , openMaster
    , itemAt
    , hasBook
    , lookupContext
    , suggestions
    , consulted
    , fillIn
    )
where

import Brick.Focus (FocusRing, focusGetCurrent, focusRing)
import Brick.Widgets.Edit (Editor, applyEdit, editorText, getEditContents)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (isJust, isNothing)
import Data.Text (Text)
import System.FilePath (takeDirectory, (</>))

import Data.Text qualified as T
import Data.Text.Zipper qualified as Zipper

import Domain.Book (BookState, bookIdentity)
import Domain.Book.Settings (BookInput (..), bookContents)
import Domain.Book.Transaction (TxHeader (txId))
import Domain.Shared.Id (Id (..), Kind (KTx))
import Infrastructure.OpenBook
import Interface.Catalog.Export.Wizard (defaultDestinationName)
import Interface.Catalog.Keys (formKeys, recoveryFormKeys)
import Interface.Catalog.Language (Language)
import Interface.Controller.Export.Wizard (WizardState (..), defaultWizard)
import Interface.Controller.Finance.FinanceList
import Interface.Controller.Form (FormKey)
import Interface.Controller.Keys
    ( HelpScreen (..)
    , ScreenKeys
    )
import Interface.Controller.Management.Budget
    ( ManagementSelection (..)
    , ManagementTab (..)
    , defaultSelection
    )
import Interface.Controller.Master.Lookup (Lookup, suggestionLimit)
import Interface.Controller.Master.MasterList (MasterTab (..))
import Interface.Controller.Traceability.Browse
import Interface.Forms
import Interface.Preferences (Preferences (..))
import Interface.Presenter.Export.Wizard (WizardScreen (..), presentWizard)
import Interface.Presenter.Finance.FinanceList (FinanceScreen (..), presentFinance)
import Interface.Presenter.Journal.JournalList
    ( JournalScreen (..)
    , RowView (..)
    , presentJournal
    )
import Interface.Presenter.Management.Budget (ManagementScreen (..), presentManagement)
import Interface.Presenter.Master.Lookup (LookupItem (..), LookupScreen (..), presentLookup)
import Interface.Presenter.Master.MasterList
    ( MasterItem
    , MasterRow (..)
    , MasterScreen (..)
    , presentMaster
    )
import Interface.Presenter.Traceability.Explain (ExplainRow, presentExplainRows)
import Interface.Tui.State
import Interface.View.Name (Name (..))
import Query.ManagementView (recordedOn)
import Query.Traceability (TraceProjection, projectTrace)


backMode :: Back -> Mode
backMode = \case
    ToJournal -> Browsing
    ToMaster tab row -> Viewing tab row


fillOut :: Ord f => FormKind f -> Back -> [(f, Text)] -> Mode
fillOut kind back fields =
    Filling
        kind
        back
        (focusRing names)
        [(field, editorText n (Just 1) value) | (n, (field, value)) <- zip names fields]
        Nothing
    where
        names = map FieldName [0 .. length fields - 1]


-- | 画面に使う設定（設定の編集中は編集中の値）。
shown :: Tui -> Preferences
shown t = case mode t of
    Setting _ draft -> draft
    _ -> prefs t


language :: Tui -> Language
language = prefLanguage . shown


bookState :: Tui -> BookState
bookState = openedState . openedBook


journal :: Tui -> JournalScreen
journal t =
    presentJournal (language t) (bookName . bookContents <$> bookIdentity state) (journalQuery t) state
    where
        state = bookState t


rows :: Tui -> [RowView]
rows = screenRows . journal


finance :: Tui -> FinanceTab -> FinanceScreen
finance t tab = presentFinance (language t) (today t) tab (financeQuery t) (bookState t)


management :: Tui -> ManagementTab -> ManagementSelection -> ManagementScreen
management t tab selection =
    presentManagement (language t) (today t) tab selection recorded (bookState t)
    where
        recorded = recordedOn (timeZone t) (openedTxHistory (openedBook t))


-- | 管理会計画面を開く（最初は予算予実、選択は全件）。
openManagement :: Tui -> Tui
openManagement t =
    t {mode = ViewingManagement BudgetTab' 0 defaultSelection, notice = Nothing}


-- | 出力ウィザードを開く（保存場所の既定は帳簿フォルダの外）。
openExport :: Tui -> Tui
openExport t =
    t {
        mode =
            Exporting
                defaultWizard
                ( editorText
                    FilterField
                    (Just 1)
                    ( T.pack
                        ( takeDirectory (openedRoot (openedBook t))
                            </> T.unpack (defaultDestinationName 0)
                        )
                    )
                )
        , notice = Nothing
        }


wizard :: Tui -> WizardState -> Editor Text Name -> WizardScreen
wizard t state editor =
    presentWizard
        (language t)
        (today t)
        state
        (T.concat (getEditContents editor))
        projection
        (bookState t)
    where
        projection =
            either
                (const Nothing)
                Just
                (projectTrace [(header, toList' events) | (header, events) <- openedTxHistory (openedBook t)])
        toList' = foldr (:) []


helpScreenOf :: Mode -> HelpScreen
helpScreenOf = \case
    Browsing -> JournalHelpScreen
    ViewingFinance _ _ -> FinanceHelpScreen
    ViewingManagement {} -> ManagementHelpScreen
    Exporting {} -> ExportHelpScreen
    Viewing _ _ -> MasterHelpScreen
    Setting _ _ -> SettingsHelpScreen
    ShowingRecovery {} -> FormHelpScreen
    Filling _ _ _ _ (Just _) -> LookupHelpScreen
    Filling {} -> FormHelpScreen
    Exploring {} -> ExploreHelpScreen
    Explaining {} -> ExplainHelpScreen
    Scheduling {} -> ScheduleHelpScreen
    ConfirmingForm {} -> FormHelpScreen
    Filtering _ _ -> JournalHelpScreen
    Confirming _ back -> helpScreenOf back


explained :: Tui -> TraceProjection -> Trail -> [ExplainRow]
explained t projection (Trail ((subject, _) :| _)) =
    presentExplainRows (language t) (bookState t) projection subject


txIds :: Tui -> [Id 'KTx]
txIds t = [txId header | (header, _) <- openedTxHistory (openedBook t)]


master :: Tui -> MasterTab -> MasterScreen
master t tab = presentMaster (language t) (today t) tab (bookState t)


-- | マスタ画面を開く（最初は科目のタブ）。
openMaster :: Tui -> Tui
openMaster t = t {mode = Viewing AccountsTab 0, notice = Nothing}


-- | 表の @row@ 行目の項目（見出しの行なら 'Nothing'）。
itemAt :: MasterScreen -> Int -> Maybe MasterItem
itemAt screen row = case drop row (masterRows screen) of
    ItemRow item _ : _ -> Just item
    _ -> Nothing


hasBook :: Tui -> Bool
hasBook = not . isNothing . bookIdentity . bookState


-- | 選んでいる欄の位置・欄が受けるマスタ・打った文字（マスタを受けない欄なら 'Nothing'）。
lookupContext
    :: FormKind f -> FocusRing Name -> [(f, Editor Text Name)] -> Maybe (Int, Lookup, Text)
lookupContext kind ring fields = case focusGetCurrent ring of
    Just (FieldName i) -> case drop i fields of
        (field, editor) : _ -> (i,,T.strip (T.concat (getEditContents editor))) <$> fieldLookup kind field
        [] -> Nothing
    _ -> Nothing


-- | 入力欄の画面のキー（マスタを受ける欄か、復旧コードを尋ねる画面かで変わる）。
formKeysOf
    :: Language -> FormKind f -> FocusRing Name -> [(f, Editor Text Name)] -> ScreenKeys FormKey
formKeysOf lang kind ring fields = case kind of
    RecoveryForm {} -> recoveryFormKeys lang
    _ -> formKeys lang (isJust (lookupContext kind ring fields))


-- | 欄の下に出す候補：打った文字から始まる項目（何も打っていなければ出さない）。
suggestions :: Tui -> Lookup -> Text -> [LookupItem]
suggestions t l typed
    | T.null typed = []
    | otherwise = take suggestionLimit (lookupItems (presentLookup (language t) l typed (bookState t)))


-- | 重ねて開くマスタ（全部の項目）。
consulted :: Tui -> Lookup -> LookupScreen
consulted t l = presentLookup (language t) l mempty (bookState t)


-- | 選んだ欄の値を、選んだ項目の値に置き換える（カーソルは末尾）。
fillIn :: Int -> Text -> [(f, Editor Text Name)] -> [(f, Editor Text Name)]
fillIn target value = zipWith put' [0 ..]
    where
        put' i (field, editor)
            | i == target =
                (field, applyEdit (const (Zipper.gotoEOL (Zipper.textZipper [value] (Just 1)))) editor)
            | otherwise = (field, editor)
