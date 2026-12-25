{- | コントローラー：マスタ画面（設計書 11.7、FR-MST-006）。拠点・部門・科目・取引先・仕訳辞書のタブを持つ。

タブは端で反対の端に戻り、行の選択は端で止まる（既定のキーと説明は 'Interface.Catalog.Keys'）。
-}
module Interface.Controller.Master.MasterList
    ( MasterTab (..)
    , MasterKey (..)
    , nextTab
    , previousTab
    , moveSelection
    )
where


data MasterTab
    = OfficesTab
    | DepartmentsTab
    | AccountsTab
    | CounterpartiesTab
    | TemplatesTab
    | ContractsTab
    | DeadlinesTab
    deriving stock (Bounded, Enum, Eq, Ord, Show)


data MasterKey
    = NextTab
    | PreviousTab
    | MasterPrevious
    | MasterNext
    | -- | 選んだタブの項目の追加・変更・使用の停止と再開（拠点は閉鎖）・主たる拠点・科目の移動・補助科目の追加・補助科目の指定
      AddItem
    | EditItem
    | ToggleItem
    | MakePrimary
    | MoveItem
    | AddSubItem
    | RequirementItem
    | -- | 仕訳辞書を下書きに展開する（MS8）
      ApplyItem
    | -- | 契約書の証憑の紐付けと解除（FR-CTR-004）
      LinkEvidenceItem
    | UnlinkEvidenceItem
    | -- | 返済の予定を開く（FR-SCH-009）
      ScheduleItem
    | -- | 期限の完了記録と取消（FR-DLN-005）
      CompleteItem
    | MasterHelp
    | CloseMaster
    | QuitFromMaster
    deriving stock (Bounded, Enum, Eq, Ord, Show)


nextTab :: MasterTab -> MasterTab
nextTab tab = if tab == maxBound then minBound else succ tab


previousTab :: MasterTab -> MasterTab
previousTab tab = if tab == minBound then maxBound else pred tab


-- | 選んだ行を @delta@ だけ動かす（行が @count@ 件のとき、端で止まる）。
moveSelection :: Int -> Int -> Int -> Int
moveSelection count delta current = max 0 (min (count - 1) (current + delta))
