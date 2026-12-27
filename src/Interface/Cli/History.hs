-- | 変更履歴・ラベル・差分・記録した値の抹消のコマンドの構文（@owl log@・@owl label@・@owl diff@・@owl redact@、設計書 6.14・9.15.3）。
module Interface.Cli.History
    ( HistoryAction (..)
    , logCommand
    , labelCommand
    , diffCommand
    , RedactionAction (..)
    , redactionCommand
    )
where

import Control.Monad (guard)
import Data.Containers.ListUtils (nubOrd)
import Data.List.NonEmpty (NonEmpty, nonEmpty)
import Data.Maybe (isNothing)
import Data.Text (Text)
import Data.Time.Calendar (Day)
import Text.Read (readMaybe)

import Data.Text qualified as T

import Interface.Cli.Args


-- | 変更履歴（@owl log@）・ラベル（@owl label@）・意味的差分（@owl diff@）（設計書 6.14・11.2）。
data HistoryAction
    = -- | 識別子を指定すれば、その記録に関わる Tx だけ
      LogAction (Maybe Text)
    | -- | 名前と、付ける Tx（省けば今の末端）
      LabelAttachAction Text (Maybe Text)
    | LabelListAction
    | -- | 比較元・比較先（省けば現在）・集計の会計日（省けば今日）
      DiffAction Text (Maybe Text) (Maybe Day)
    deriving stock (Eq, Show)


logCommand :: [String] -> Maybe (FilePath, HistoryAction)
logCommand args = do
    (book, a) <- parsedFilled [] [] [] args
    (book,) <$> case map T.pack (positional a) of
        [] -> Just (LogAction Nothing)
        [target] -> Just (LogAction (Just target))
        _ -> Nothing


labelCommand :: [String] -> Maybe (FilePath, HistoryAction)
labelCommand args = do
    (book, a) <- parsedFilled [] [] [] args
    (book,) <$> case map T.pack (positional a) of
        ["list"] -> Just LabelListAction
        [name] -> Just (LabelAttachAction name Nothing)
        [name, tx] -> Just (LabelAttachAction name (Just tx))
        _ -> Nothing


diffCommand :: [String] -> Maybe (FilePath, HistoryAction)
diffCommand args = do
    (book, a) <- parsedFilled [] [] ["--as-of"] args
    asOf <- optionalDay "--as-of" a
    (book,) <$> case map T.pack (positional a) of
        [from] -> Just (DiffAction from Nothing asOf)
        [from, to] -> Just (DiffAction from (Just to) asOf)
        _ -> Nothing


-- | 記録した自由記述の値の一覧と抹消（@owl redact@、設計書 9.15.3）。
data RedactionAction
    = -- | Tx か記録の識別子（記録なら、それに関わる Tx のすべての値）
      ListValuesAction Text
    | -- | 宣言したが、実体をまだ消していない抹消（9.15.4）
      ListPendingAction
    | -- | Tx・値の番号・理由・確認したか
      RedactValuesAction Text (NonEmpty Int) Text Bool
    deriving stock (Eq, Show)


redactionCommand :: [String] -> Maybe (FilePath, RedactionAction)
redactionCommand args
    | "--pending" `elem` args = do
        (book, a) <- parsed ["--pending"] [] [] args
        (book, ListPendingAction) <$ guard (null (positional a))
redactionCommand args = do
    (book, a) <- parsed ["--yes"] [] ["--value", "--reason"] args
    target <- case positional a of
        [t] -> Just (T.pack t)
        _ -> Nothing
    (book,) <$> case text "--value" a of
        Nothing -> ListValuesAction target <$ guard (isNothing (text "--reason" a) && not (flag "--yes" a))
        Just raw -> do
            numbers <- traverse (readMaybe . T.unpack) (T.splitOn "," raw) >>= nonEmpty . nubOrd
            reason <- required "--reason" a
            Just (RedactValuesAction target numbers reason (flag "--yes" a))
