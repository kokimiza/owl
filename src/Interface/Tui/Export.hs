-- | 出力ウィザードのキーと書き出し
module Interface.Tui.Export
    ( exporting
    , writeWizard
    )
where

import Brick.Main (halt)
import Brick.Types (BrickEvent (..), EventM, nestEventM')
import Brick.Widgets.Edit (Editor, editorText, getEditContents, handleEditorEvent)
import Control.Monad (void)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.State.Strict (put)
import Data.Text (Text)
import System.FilePath (takeDirectory, (</>))

import Data.Text qualified as T
import Graphics.Vty qualified as Vty

import Infrastructure.OpenBook
import Interface.Catalog.Export.Wizard
    ( WizardText (..)
    , defaultDestinationName
    , wizardText
    )
import Interface.Catalog.Keys (wizardKeys)
import Interface.Controller.Export.Wizard
    ( WizardKey (..)
    , WizardState (..)
    , cyclePeriod
    , cyclePurpose
    , moveWizardRow
    )
import Interface.Controller.Sandbox.Working (bannerOf, markedAs)
import Interface.Presenter.Export.Export (presentExportFileError, presentExportWarnings)
import Interface.Presenter.Export.Wizard (WizardScreen (..))
import Interface.Presenter.Notice (Notice (..), Tone (..))
import Interface.Tui.Screen
import Interface.Tui.State
import Interface.Tui.Transit
import Interface.View.Name (Name (..))
import Query.Export (ExportDocument (..))


-- | 出力ウィザードのキー。
exporting
    :: Tui -> WizardState -> Editor Text Name -> Vty.Key -> [Vty.Modifier] -> EventM Name Tui ()
exporting t state editor key mods
    -- 保存場所の行では文字入力を優先する（移動・確定・取消だけ操作として扱う）
    | wzRow state == 2
    , key `notElem` [Vty.KUp, Vty.KDown, Vty.KEnter, Vty.KEsc] = do
        editor' <- nestEventM' editor (handleEditorEvent (VtyEvent (Vty.EvKey key mods)))
        put t {mode = Exporting state editor'}
    | otherwise =
        void $ dispatch (wizardKeys (language t)) key [] \case
            WizardPrevious -> put t {mode = Exporting (moveWizardRow (-1) state) editor}
            WizardNext -> put t {mode = Exporting (moveWizardRow 1 state) editor}
            WizardValuePrevious -> changeValue (-1)
            WizardValueNext -> changeValue 1
            WizardConfirm
                | wzRow state == 3 -> writeWizard t state editor
                | otherwise -> put t {mode = Exporting (moveWizardRow 1 state) editor}
            WizardOpenMaster -> put (openMaster t)
            WizardHelp -> put t {helpOpen = True}
            WizardClose -> put t {mode = Browsing, notice = Nothing}
            WizardQuit -> halt
    where
        changeValue delta = case wzRow state of
            0 ->
                let
                    state' = cyclePurpose delta state
                    destination =
                        takeDirectory (openedRoot (openedBook t))
                            </> T.unpack
                                (defaultDestinationName (fromEnum (wzPurpose state')))
                in
                    put
                        t {
                            mode =
                                Exporting
                                    state'
                                    (editorText FilterField (Just 1) (T.pack destination))
                            }
            1 -> put t {mode = Exporting (cyclePeriod delta state) editor}
            _ -> pure ()


-- | ウィザードの選択のとおりにファイルへ書き出す。
writeWizard :: Tui -> WizardState -> Editor Text Name -> EventM Name Tui ()
writeWizard t state editor = case wzDocument screen of
    Nothing ->
        put
            t {
                notice =
                    Just
                        ( Notice
                            Failed
                            [wizardText (language t) (WriteFailed (wzPreviewTitle screen))]
                        )
                }
    Just document -> do
        result <-
            liftIO
                ( writeExport
                    (openedRoot (openedBook t))
                    destination
                    ( renderExport
                        (bannerOf (language t) (openedBook t) <> presentExportWarnings (language t) document)
                        (markedAs (openedBook t) document)
                    )
                )
        case result of
            Right () ->
                put
                    t {
                        mode = Browsing
                        , notice =
                            Just
                                ( Notice
                                    Succeeded
                                    [ wizardText
                                        (language t)
                                        ( maybe
                                            (WroteFile (T.pack destination))
                                            (WriteSucceeded (T.pack destination))
                                            (documentRows document)
                                        )
                                    ]
                                )
                        }
            Left err ->
                put
                    t {
                        notice =
                            Just
                                ( Notice
                                    Failed
                                    [presentExportFileError (language t) err]
                                )
                        }
    where
        screen = wizard t state editor
        destination = T.unpack (T.strip (T.concat (getEditContents editor)))
