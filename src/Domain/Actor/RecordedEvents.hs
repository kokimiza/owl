{- | 受け取った利用者のイベントを、判断し直して確かめる（設計書 6.25.4・6.25.5、9.11.6）。

イベントを対応するコマンドへ戻し、'Domain.Actor.decide' が同じイベントを生むことまで確かめる。規則を二重に書かないためである。
パスキーの暗号の検証は基盤が行い、結果だけを受け取る。
-}
module Domain.Actor.RecordedEvents
    ( ActorRefusal (..)
    , toActorRefusal
    , RecordedStep (..)
    , recordedSteps
    , replayCommands
    , isProofPerCredential
    , sessionCredential
    )
where

import Control.Monad (unless)
import Data.Containers.ListUtils (nubOrd)
import Data.Foldable (find, foldlM)
import Data.List (sort, stripPrefix)

import Domain.Actor


-- | 本人確認に落ちた理由。隔離の理由（9.11.6）の元になる。
data ActorRefusal
    = -- | 承認の証拠が不正（改変・移し替え・停止後など）
      InvalidApproval
    | -- | サインインのセッションが不正
      InvalidSession
    | -- | 所有の証明が欠けている・不正・余分
      InvalidCredentialProof
    | -- | 承認必須の操作に承認がない
      MissingApproval
    | -- | 利用者の登録簿の規則に反する
      ActorRejected [ActorError]
    deriving stock (Eq, Show)


-- | 登録簿の規則の違反を、本人確認のどの段で落ちたかに分ける。複数あれば、証明・承認・セッションの順に示す。
toActorRefusal :: [ActorError] -> ActorRefusal
toActorRefusal errors
    | any isProof errors = InvalidCredentialProof
    | ApprovalMissing `elem` errors = MissingApproval
    | any isSession errors = InvalidSession
    | otherwise = ActorRejected errors
    where
        isProof = \case
            CredentialProofInvalid _ -> True
            _ -> False
        isSession = \case
            SessionInvalid _ -> True
            _ -> False


-- | イベントの元になった操作。サインインは、記録された証拠の検証が済んでからコマンドになる。
data RecordedStep
    = Commanded ActorCommand
    | StartedSession SessionStart
    deriving stock (Eq, Show)


-- | イベントの並びを操作へ戻す。参加と復旧は一つの操作が複数のイベントを生む。操作に戻せない並びなら 'Nothing'。
recordedSteps :: [ActorEvent] -> Maybe [RecordedStep]
recordedSteps = \case
    [] -> Just []
    ActorJoined invitation secret : ActorRegistered actor _ _ : CredentialAdded owner new : rest
        | actor == owner -> (Commanded (JoinActor invitation secret actor new) :) <$> recordedSteps rest
    ActorJoined invitation secret : CredentialAdded owner new : rest ->
        (Commanded (JoinActor invitation secret owner new) :) <$> recordedSteps rest
    ActorCredentialsReset actor _ : CredentialAdded owner new : rest
        | actor == owner -> (Commanded (RecoverOwner actor new) :) <$> recordedSteps rest
    ActorSignedIn start : rest -> (StartedSession start :) <$> recordedSteps rest
    event : rest -> (:) . Commanded <$> commandOf event <*> recordedSteps rest


-- | 一つのイベントだけを生む操作。
commandOf :: ActorEvent -> Maybe ActorCommand
commandOf = \case
    ActorRegistered actor name role -> Just (RegisterActor actor name role)
    ActorRoleChanged actor role -> Just (ChangeActorRole actor role)
    ActorRetired actor reason -> Just (RetireActor actor reason)
    CredentialAdded actor new -> Just (AddCredential actor new)
    CredentialRevoked actor credential reason -> Just (RevokeCredential actor credential reason)
    ApprovalPolicyChanged policy -> Just (ChangeApprovalPolicy policy)
    ActorInvited invitation target digest expires -> Just (InviteActor invitation target digest expires)
    ActorSignedOut session -> Just (SignOut session)
    ActorCredentialsReset _ _ -> Nothing
    ActorJoined _ _ -> Nothing
    ActorSignedIn _ -> Nothing


-- | コマンドを順に判断し直し、生まれるイベントが記録とちょうど一致することを確かめる。
replayCommands
    :: ActorContext -> ActorRegistry -> [ActorCommand] -> [ActorEvent] -> Either ActorRefusal ()
replayCommands context registry commands recorded = do
    (_, unexplained) <- foldlM step (registry, recorded) commands
    unless (null unexplained) (Left (ActorRejected []))
    where
        step (current, remaining) command = do
            produced <- either (Left . toActorRefusal) Right (decide context command current)
            rest <- maybe (Left (ActorRejected [])) Right (stripPrefix produced remaining)
            pure (foldl' (flip (applyEvent (ctxEpoch context))) current produced, rest)


-- | 所有の証明が、足すパスキーと一対一か。余分も欠けも重複も許さない（AU12）。
isProofPerCredential :: [CredentialId] -> [NewCredential] -> Bool
isProofPerCredential proofs added =
    sort proofs == sort (map newCredentialId added) && length (nubOrd proofs) == length proofs


-- | 証拠が示す、その利用者のパスキー。他の利用者のパスキーなら 'Nothing'。
sessionCredential :: ActorRegistry -> ActorId -> PasskeyEvidence -> Maybe ActorCredential
sessionCredential registry actor evidence =
    find ((== evidenceCredential evidence) . credentialId) . findCredentials
        =<< findActor actor registry
