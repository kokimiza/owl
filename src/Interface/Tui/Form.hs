-- | 入力欄と確認の画面のキー
module Interface.Tui.Form
    ( confirmingForm
    , submitForm
    , fillForm
    , showRecovery
    , edit
    , editFocused
    )
where

import Brick.Focus (FocusRing, focusGetCurrent, focusNext, focusPrev)
import Brick.Main (halt)
import Brick.Types (BrickEvent (..), EventM, nestEventM')
import Brick.Widgets.Edit (Editor, getEditContents, handleEditorEvent)
import Control.Monad (unless, void)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.State.Strict (put)
import Data.Foldable (traverse_)
import Data.List (findIndex)
import Data.Maybe (fromMaybe, isNothing)
import Data.Text (Text)

import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Graphics.Vty qualified as Vty

import Infrastructure.OpenBook
import Interface.Catalog.Keys (lookupKeys, shownRecoveryKeys)
import Interface.Controller.Book.CreateBook (BookField, bookUseCase)
import Interface.Controller.Book.Recovery (ShownRecoveryKey (..), recoveryFields)
import Interface.Controller.Form (Form, FormKey (..))
import Interface.Controller.Master.Lookup (LookupKey (..))
import Interface.Controller.Master.MasterList (moveSelection)
import Interface.Controller.Transaction.RecordTransaction (transactionRequest)
import Interface.Forms
import Interface.Presenter.Failure (presentFieldErrors)
import Interface.Presenter.Master.Lookup (LookupItem (..), LookupScreen (..))
import Interface.Presenter.Transaction.RecordTransaction (presentTransactionConfirmation)
import Interface.Tui.Explore
import Interface.Tui.Screen
import Interface.Tui.State
import Interface.Tui.Transit
import Interface.View.Name (Name (..))


-- | 取引の記録の確認画面のキー。
confirmingForm
    :: Ord f
    => Tui
    -> FormKind f
    -> Back
    -> FocusRing Name
    -> [(f, Editor Text Name)]
    -> Vty.Key
    -> EventM Name Tui ()
confirmingForm t kind back ring fields = \case
    Vty.KEsc -> put t {mode = Filling kind back ring fields Nothing, notice = Nothing}
    Vty.KEnter -> submitForm t kind back ring fields
    _ -> pure ()


-- | 入力欄の内容を送る。できなければ入力欄に戻す。
submitForm
    :: Ord f
    => Tui
    -> FormKind f
    -> Back
    -> FocusRing Name
    -> [(f, Editor Text Name)]
    -> EventM Name Tui ()
submitForm t kind back ring fields =
    transit t (formActivity kind) do
        (next, said) <- submit (language t) (openedBook t) kind form
        traverse_ (reindex t) next
        pure \current -> case next of
            Just s ->
                current {
                    openedBook = s
                    , mode = backMode back
                    , notice = Just said
                    , pulse = checked (clock current) s (pulse current)
                    }
            Nothing ->
                current {
                    mode = Filling kind back ring fields Nothing
                    , notice = Just said
                    }
    where
        form = Map.fromList [(f, T.concat (getEditContents e)) | (f, e) <- fields]


-- | 入力欄の画面のキー。
fillForm
    :: Ord f
    => Tui
    -> FormKind f
    -> Back
    -> FocusRing Name
    -> [(f, Editor Text Name)]
    -> Maybe Picking
    -> Vty.Key
    -> [Vty.Modifier]
    -> EventM Name Tui ()
fillForm t kind back ring fields picking key mods = case (context, picking) of
    -- 一覧から選んでいる：↑↓ で選び、Enter で欄に入れ、Esc で閉じる
    (Just (i, l, typed), Just p) -> do
        let
            (items, index, again) = case p of
                Suggesting n -> (suggestions t l typed, n, Suggesting)
                Consulting n -> (lookupItems (consulted t l), n, Consulting)
            pickAt q = put t {mode = Filling kind back ring fields q}
            acceptWith ring' = case drop index items of
                item : _ ->
                    put t {mode = Filling kind back ring' (fillIn i (itemValue item) fields) Nothing}
                [] -> pickAt Nothing
        handled <- dispatch (lookupKeys (language t)) key mods \case
            PickPrevious -> pickAt (Just (again (moveSelection (length items) (-1) index)))
            PickNext -> pickAt (Just (again (moveSelection (length items) 1 index)))
            PickAccept -> acceptWith ring
            PickAcceptNext -> acceptWith (focusNext ring)
            PickAcceptPrevious -> acceptWith (focusPrev ring)
            PickClose -> pickAt Nothing
        -- 候補を選ぶ途中で文字を打てば、候補から欄に戻ってそのまま入力する（重ねたマスタでは受けない）
        unless handled case p of
            Suggesting _ -> edit t kind back ring fields key mods
            Consulting _ -> pure ()
    _ -> do
        handled <- dispatch (formKeysOf (language t) kind ring fields) key mods \case
            CancelForm
                -- 語をもう一度見る。次に隠すときは、別の場所を選び直す
                | RecoveryForm code _ book <- kind ->
                    put t {mode = ShowingRecovery code book back, notice = Nothing}
                | hasBook t -> put t {mode = backMode back, notice = Nothing}
                | otherwise -> halt
            NextField -> put t {mode = Filling kind back (focusNext ring) fields Nothing}
            PreviousField -> put t {mode = Filling kind back (focusPrev ring) fields Nothing}
            -- 鍵のない帳簿のフォルダなら、先に復旧コードを示して確かめる（9.8.5）
            SubmitForm
                | BookForm <- kind
                , isNothing (openedRepository (openedBook t))
                , Right _ <- bookUseCase form -> do
                    code <- liftIO newRecoveryCode
                    put t {mode = ShowingRecovery code form back, notice = Nothing}
                | TransactionForm <- kind -> case transactionRequest form of
                    Right request ->
                        put
                            t {
                                mode =
                                    ConfirmingForm
                                        kind
                                        back
                                        ring
                                        fields
                                        (presentTransactionConfirmation (language t) (openedState (openedBook t)) request)
                                , notice = Nothing
                                }
                    Left errors ->
                        put
                            t {
                                notice =
                                    Just
                                        ( presentFieldErrors
                                            (language t)
                                            (fieldLabel (language t) TransactionForm)
                                            errors
                                        )
                                }
                | otherwise -> submitForm t kind back ring fields
            ChooseSuggestion -> case context of
                Just (_, l, typed)
                    | not (null (suggestions t l typed)) ->
                        put t {mode = Filling kind back ring fields (Just (Suggesting 0))}
                _ -> pure ()
            -- 打った文字から始まる最初の項目を選んだ状態で開く
            BrowseMaster -> case context of
                Just (_, l, typed) ->
                    let
                        start = fromMaybe 0 (findIndex ((typed `T.isPrefixOf`) . itemValue) (lookupItems (consulted t l)))
                    in
                        put t {mode = Filling kind back ring fields (Just (Consulting start))}
                Nothing -> pure ()
        -- 操作のキーでなければ、選んだ入力欄への入力
        unless handled (edit t kind back ring fields key mods)
    where
        context = lookupContext kind ring fields
        form = Map.fromList [(f, T.concat (getEditContents e)) | (f, e) <- fields]


-- | 復旧コードの 24 語を示す画面のキー。隠すときに、尋ねる場所を選ぶ（9.8.5）。
showRecovery
    :: Tui -> RecoveryCode -> Form BookField -> Back -> Vty.Key -> [Vty.Modifier] -> EventM Name Tui ()
showRecovery t code book back key mods =
    void $ dispatch (shownRecoveryKeys (language t)) key mods \case
        HideRecovery -> do
            check <- liftIO (chooseRecoveryCheck code)
            put t {mode = fillOut (RecoveryForm code check book) back recoveryFields, notice = Nothing}
        LeaveRecovery -> put t {mode = fillOut BookForm back (Map.toList book), notice = Nothing}


-- | 選んだ欄に、打った文字を入れる。
edit
    :: Ord f
    => Tui
    -> FormKind f
    -> Back
    -> FocusRing Name
    -> [(f, Editor Text Name)]
    -> Vty.Key
    -> [Vty.Modifier]
    -> EventM Name Tui ()
edit t kind back ring fields key mods = do
    edited <- traverse (editFocused key mods (focusGetCurrent ring)) (zip [0 ..] fields)
    put t {mode = Filling kind back ring edited Nothing}


-- | 選んでいる欄だけが、打った文字を受ける。
editFocused
    :: Vty.Key
    -> [Vty.Modifier]
    -> Maybe Name
    -> (Int, (f, Editor Text Name))
    -> EventM Name Tui (f, Editor Text Name)
editFocused key mods current (i, (field, editor))
    | current == Just (FieldName i) =
        (field,) <$> nestEventM' editor (handleEditorEvent (VtyEvent (Vty.EvKey key mods)))
    | otherwise = pure (field, editor)
