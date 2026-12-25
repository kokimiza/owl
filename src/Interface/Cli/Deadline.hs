-- | 期限のコマンドの構文（@owl deadlines@、設計書 6.27）。
module Interface.Cli.Deadline
    ( DeadlinesAction (..)
    , deadlinesCommand
    )
where

import Data.Text (Text)
import Data.Time.Calendar (Day)

import Data.Text qualified as T

import Interface.Cli.Args


-- | 期限の操作（設計書 6.27）。期限の識別子は一覧に示す文字列。
data DeadlinesAction
    = -- | 開始日・終了日（省略時は今日から1年）・完了済みも示すか
      ListDeadlinesAction (Maybe Day) (Maybe Day) Bool
    | -- | 期限・完了日（省略時は今日）・メモ
      CompleteDeadlineAction Text (Maybe Day) (Maybe Text)
    | -- | 期限・取消の理由
      ReopenDeadlineAction Text Text
    | -- | 同梱の法令規則を帳簿へ採用する（規則フォルダの指定。省略時は同梱）
      AdoptRulesAction (Maybe FilePath)
    deriving stock (Eq, Show)


deadlinesCommand :: [String] -> Maybe (FilePath, DeadlinesAction)
deadlinesCommand args = do
    (book, a) <-
        parsedFilled ["--all"] [] ["--from", "--to", "--on", "--note", "--reason", "--rules"] args
    (book,) <$> case map T.pack (positional a) of
        [] -> do
            only ["--from", "--to", "--all"] a
            (from, to) <- dayRange "--from" "--to" a
            Just (ListDeadlinesAction from to (flag "--all" a))
        ["complete", deadline] -> do
            only ["--on", "--note"] a
            on <- optionalDay "--on" a
            Just (CompleteDeadlineAction deadline on (text "--note" a))
        ["reopen", deadline] -> only ["--reason"] a *> (ReopenDeadlineAction deadline <$> required "--reason" a)
        ["adopt-rules"] -> AdoptRulesAction (lookup "--rules" (valued a)) <$ only ["--rules"] a
        _ -> Nothing
