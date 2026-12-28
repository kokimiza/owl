-- | 利用者と本人確認のコマンドの構文（@owl actor@・@owl signin@、設計書 6.25.7）。
module Interface.Cli.Actor
    ( ActorAction (..)
    , actorCommand
    , signInCommand
    )
where

import Data.Text (Text)

import Data.Text qualified as T

import Domain.Actor.Registry (ActorRole (..))
import Interface.Cli.Args
import Interface.Cli.Secret (SecretText (..))


-- | 利用者と本人確認の操作（設計書 6.25.7）。
data ActorAction
    = -- | 表示名・パスキーを登録するか・ラベル・承認を必須にするか
      SetupActorAction Text Bool (Maybe Text) Bool
    | -- | 新しい利用者の表示名と役割
      InviteActorAction Text ActorRole
    | -- | 既存の利用者へのパスキー追加の招待
      InvitePasskeyAction Text
    | JoinActorAction SecretText (Maybe Text)
    | ListInvitationsAction
    | -- | 招待・取り消しの理由
      WithdrawInvitationAction Text Text
    | ListActorsAction
    | ShowActorAction (Maybe Text)
    | ChangeActorRoleAction Text ActorRole
    | -- | 利用者・引退の理由
      RetireActorAction Text Text
    | -- | 利用者・パスキーのラベル・停止の理由
      RevokePasskeyAction Text Text Text
    | -- | 承認を必須にするか
      ActorPolicyAction Bool
    deriving stock (Eq, Show)


actorCommand :: [String] -> Maybe (FilePath, ActorAction)
actorCommand args = do
    (book, a) <-
        parsedFilled
            ["--passkey", "--require-approval"]
            []
            ["--role", "--reason", "--label", "--passkey-for"]
            args
    (book,) <$> case map T.pack (positional a) of
        ["setup", name] ->
            SetupActorAction name (flag "--passkey" a) (text "--label" a) (flag "--require-approval" a)
                <$ only ["--label", "--passkey", "--require-approval"] a
        ["invite", name] ->
            only ["--role"] a *> (InviteActorAction name <$> maybe (Just Member) roleOf (text "--role" a))
        ["invite"] -> only ["--passkey-for"] a *> (InvitePasskeyAction <$> text "--passkey-for" a)
        ["join", code] -> JoinActorAction (SecretText code) (text "--label" a) <$ only ["--label"] a
        ["invitations"] -> ListInvitationsAction <$ only [] a
        ["withdraw", invitation] ->
            only ["--reason"] a *> (WithdrawInvitationAction invitation <$> required "--reason" a)
        ["list"] -> ListActorsAction <$ only [] a
        ["show"] -> ShowActorAction Nothing <$ only [] a
        ["show", actor] -> ShowActorAction (Just actor) <$ only [] a
        ["role", actor, word] -> only [] a *> (ChangeActorRoleAction actor <$> roleOf word)
        ["retire", actor] -> only ["--reason"] a *> (RetireActorAction actor <$> required "--reason" a)
        ["passkey", "revoke", actor, label] ->
            only ["--reason"] a *> (RevokePasskeyAction actor label <$> required "--reason" a)
        ["policy", "require"] -> ActorPolicyAction True <$ only [] a
        ["policy", "optional"] -> ActorPolicyAction False <$ only [] a
        _ -> Nothing
    where
        roleOf :: Text -> Maybe ActorRole
        roleOf word = lookup word [("owner", Owner), ("member", Member)]


-- | 利用者（省略時は既定の利用者）。
signInCommand :: [String] -> Maybe (FilePath, Maybe Text)
signInCommand args = do
    (book, a) <- parsedFilled [] [] [] args
    case positional a of
        [] -> Just (book, Nothing)
        [actor] -> Just (book, Just (T.pack actor))
        _ -> Nothing
