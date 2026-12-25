-- | 使い方を示すサブコマンドと、引数の誤り（設計書 11.2）。
module Interface.Cli.Command
    ( Command (..)
    , LaunchError (..)
    , Misuse (..)
    )
where

import Data.List.NonEmpty (NonEmpty)
import Data.Text (Text)


-- | 使い方を示すサブコマンド。
data Command
    = Check
    | Status
    | Doctor
    | Unlock
    | Backup
    | Restore
    | Init
    | Migrate
    | Recover
    | RotateKeys
    | Evidence
    | Storage
    | Compliance
    | Redact
    | Cache
    | Serve
    | Sync
    | Explore
    | Peer
    | Actor
    | SignIn
    | Trace
    | Graph
    | Explain
    | Log
    | Label
    | Diff
    | Sandbox
    | Export
    | Contract
    | DeadlinesCommand
    | Schedule
    | Dim
    | Dept
    | Recurring
    | Reversal
    | Forecast
    | Close
    | Period
    | AssetCommand
    | Report
    | Clear
    | Reconcile
    | TaxpayerCommand
    | TaxCommand
    | Event
    | Match
    | Journal
    | Opening
    | Post
    | Reverse
    | Decide
    | Assess
    | Add
    | ShowCommand
    | Import
    | PolicyCommand
    | BookCommand
    | AccountCommand
    | Master
    | Amend
    | Find
    | Review
    | Items
    deriving stock (Bounded, Enum, Eq, Show)


data LaunchError
    = UnknownCommand String
    | UnknownOption String
    | -- | このコマンドが使わないオプション（黙って捨てない）
      UnusedOption String
    | -- | 二度指定したオプションのうち、使われていない方（どちらの値を採るか黙って決めない）
      DuplicateOption String
    | MissingValue String
    | ExtraArgument String
    | ConflictingOptions
    | BadAddress Text
    | -- | サブコマンドの引数が足りない・多すぎる・組み合わせられない
      CommandUsage Command
    | -- | 'CommandUsage' に、直すところと、当てはまる書き方を付けたもの（"Interface.Cli.Diagnosis"）
      Misused Misuse [Text]
    deriving stock (Eq, Show)


-- | サブコマンドの引数の、直すところ。
data Misuse
    = -- | 誤りではなく、書き方を尋ねている（@--help@）
      HelpAsked
    | -- | この書き方では使わないオプション
      NotUsedHere Text
    | -- | 値のないオプション
      NeedsValue Text
    | -- | 足りないオプション
      NeedsOptions (NonEmpty Text)
    | -- | 値の形か、ほかのオプションとの組み合わせが違うオプションとその値
      RefusesValue Text Text
    | -- | 当てはまる書き方がない
      NoSuchForm
    deriving stock (Eq, Show)
