-- | 仮想帳簿のコマンドの構文（@owl sandbox@、設計書 6.24.8・11.2）。
module Interface.Cli.Sandbox
    ( SandboxAction (..)
    , sandboxCommand
    )
where

import Data.Text (Text)
import Data.Time.Calendar (Day)

import Data.Text qualified as T

import Interface.Cli.Args


data SandboxAction
    = -- | 名前と、起点（省けば今の正本の末端）
      NewSandboxAction Text (Maybe Text)
    | ListSandboxesAction
    | -- | 仮想帳簿の ID か名前
      SwitchSandboxAction Text
    | -- | 正本に戻す
      LeaveSandboxAction
    | -- | 仮想帳簿（省けば使っているもの）と、集計の会計日（省けば最も遅い確定仕訳の日）
      DiffSandboxAction (Maybe Text) (Maybe Day)
    | DiscardSandboxAction Text
    deriving stock (Eq, Show)


sandboxCommand :: [String] -> Maybe (FilePath, SandboxAction)
sandboxCommand = \case
    "new" : rest -> do
        (book, a) <- parsedFilled [] [] ["--from"] rest
        (book,) <$> case positional a of
            [name] -> Just (NewSandboxAction (T.pack name) (text "--from" a))
            _ -> Nothing
    "list" : rest -> (,ListSandboxesAction) <$> bookOnly rest
    "switch" : rest -> one SwitchSandboxAction rest
    "leave" : rest -> (,LeaveSandboxAction) <$> bookOnly rest
    "diff" : rest -> do
        (book, a) <- parsedFilled [] [] ["--as-of"] rest
        asOf <- optionalDay "--as-of" a
        (book,) <$> case positional a of
            [] -> Just (DiffSandboxAction Nothing asOf)
            [wanted] -> Just (DiffSandboxAction (Just (T.pack wanted)) asOf)
            _ -> Nothing
    "discard" : rest -> one DiscardSandboxAction rest
    _ -> Nothing
    where
        one action rest = do
            (book, a) <- parsedFilled [] [] [] rest
            case positional a of
                [wanted] -> Just (book, action (T.pack wanted))
                _ -> Nothing
