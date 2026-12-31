-- | 読み取った起動の引数（設計書 11.2）。
module Interface.Cli.Invocation
    ( Subject (..)
    , usualSubject
    , PasskeyResetInput (..)
    , Invocation (..)
    )
where

import Data.Text (Text)

import Interface.Cli.Actor (ActorAction)
import Interface.Cli.Contract (ContractAction)
import Interface.Cli.Deadline (DeadlinesAction)
import Interface.Cli.Export (ExportAction)
import Interface.Cli.History (HistoryAction, RedactionAction)
import Interface.Cli.Launch (Launch, Service)
import Interface.Cli.Listing (Listing)
import Interface.Cli.Operation (Operation)
import Interface.Cli.Original (OriginalAction)
import Interface.Cli.Peer (PeerAction)
import Interface.Cli.Sandbox (SandboxAction)
import Interface.Cli.Trace (TraceAction)


-- | 操作の主体の指定（設計書 10.3）：@--actor <利用者>@ と、任意の承認 @--approve@。
data Subject = Subject {
    subjectActor :: Maybe Text
    , subjectApprove :: Bool
    }
    deriving stock (Eq, Show)


-- | 指定なし：この端末のサインイン、なければ既定の利用者。
usualSubject :: Subject
usualSubject = Subject Nothing False


-- | 復旧でパスキーの登録を初期化する利用者と、新しいパスキーのラベル。
data PasskeyResetInput = PasskeyResetInput Text (Maybe Text)
    deriving stock (Eq, Show)


data Invocation
    = OpenTui Launch
    | -- | 使い方を表示する（@--help@・@-h@・@help@）
      ShowHelp
    | Originals FilePath (Maybe FilePath) OriginalAction
    | InitBook FilePath [(String, String)]
    | MigrateBook FilePath Bool
    | -- | 記録を読む操作（帳簿を変えない）
      ReadBook FilePath Listing
    | -- | 帳簿・同じ記録で初期化する利用者のパスキー
      RecoverBook FilePath (Maybe PasskeyResetInput)
    | RecoveryChoices FilePath (Maybe Text)
    | RotateKeysBook FilePath
    | CheckBook FilePath
    | UnlockBook FilePath
    | -- | 帳簿・書き先（この下に @.owlbak@ を作る）・原本を含めるか
      BackupBook FilePath FilePath
    | VerifyBackup FilePath
    | -- | バックアップ・復元先
      RestoreBook FilePath FilePath
    | -- | 同期のプロセスの本体
      ServeBook Service
    | StartSync Service
    | StopSync FilePath
    | ShowSync FilePath
    | -- | 帳簿の状態（@owl status@）
      StatusBook FilePath (Maybe Text)
    | -- | 環境の診断（@owl doctor@）
      DoctorBook FilePath
    | SyncConflicts FilePath
    | -- | 帳簿・残す系列の末端・解決の理由
      ResolveSync FilePath Text Text
    | -- | 帳簿・捨てる Quarantine の ID・Equivocation の証拠も捨てるか
      SyncQuarantine FilePath (Maybe Text) Bool
    | -- | 帳簿・保存先・証憑・取得先の端末・接続する相手
      FetchEvidence FilePath (Maybe FilePath) Text (Maybe Text) [Text]
    | -- | 帳簿・探す言葉・候補の件数の上限（範囲は探索検索のクエリが確かめる）
      ExploreBook FilePath Text Int
    | -- | 帳簿・端末の操作
      Peers FilePath PeerAction
    | -- | 帳簿・利用者の操作
      Actors FilePath ActorAction
    | -- | 帳簿・利用者（省略時は既定の利用者）
      SignInBook FilePath (Maybe Text)
    | SignOutBook FilePath
    | WhoAmIBook FilePath
    | -- | 帳簿・説明系の照会（trace・graph・explain）
      ExplainBook FilePath TraceAction
    | -- | 変更履歴・ラベル・意味的差分（6.14）
      HistoryBook FilePath HistoryAction
    | -- | 仮想帳簿の操作（@owl sandbox@、6.24.8）
      Sandboxes FilePath SandboxAction
    | -- | 帳簿・記録した自由記述の値の一覧と抹消（owl redact、設計書 9.15.3）
      RedactBook FilePath RedactionAction
    | -- | 帳簿・出力の指定（owl export、設計書 10.4）
      ExportBook FilePath ExportAction
    | -- | 帳簿・契約台帳の操作（owl contract、設計書 6.26）
      Contracts FilePath ContractAction
    | -- | 帳簿・期限の操作（owl deadlines、設計書 6.27）
      Deadlines FilePath DeadlinesAction
    | -- | 帳簿・記録の操作（締め・期間・資産・報告・消込・照合、設計書 11.2）
      Operate FilePath Operation
    deriving stock (Eq, Show)
