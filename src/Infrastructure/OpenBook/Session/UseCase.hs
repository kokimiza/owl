-- | ユースケースの実行：判断・本人確認・確定した Tx の追記。
module Infrastructure.OpenBook.Session.UseCase
    ( UseCase
    , Prepared (..)
    , preparedTx
    , runUseCase
    , uniteBranches
    , prepareUseCase
    , planUseCase
    , Judged (..)
    , judgeUnapproved
    , ProofCeremony
    , prepareConfirmed
    , commandEnvFor
    , saveCommitted
    )
where

import Control.Monad.Except (ExceptT (..), runExceptT)
import Control.Monad.IO.Class (liftIO)
import Data.Bifunctor (first)
import Data.Foldable (toList)

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T

import Application.Command.Env
    ( CommandEnv
    , Committed (..)
    )
import Domain.Book (TxHeader (..))
import Domain.Shared.Digest (digestHex)
import Infrastructure.Codec.Redactable (newSaltSeed)
import Infrastructure.OpenBook.Session.State
import Infrastructure.OpenBook.Session.UseCase.Prepare
import Infrastructure.Store.Tx
    ( LoadReport (..)
    , StoreError (..)
    , StoredBook (..)
    , appendKnown
    , storedTips
    )
import Infrastructure.Sync.Store (mergeIfPossible)
import Infrastructure.Timing (Stage (..), measure)
import Query.EvidenceSearch (changedEvidence)
import Query.NetworkPulse (TrustCheck (..))


{- | ユースケースを実行し、確定した Tx を保存する。拒否・保存の失敗では帳簿もセッションも変わらない。
ponytail: 時間帯は端末のもの。帳簿の時間帯（IANA 名）への変換は時間帯データベースを入れるときに行う。
-}
runUseCase :: OpenBook -> UseCase r -> IO (Either Failure (OpenBook, r))
runUseCase session useCase = runExceptT do
    united <- ExceptT (first NotSaved <$> uniteBranches session)
    env <- liftIO (commandEnvFor united)
    prepared <- ExceptT (prepareWith env united useCase)
    ExceptT $
        saveCommitted united prepared >>= \case
            Left stale@(NotSaved (Stale _ _)) ->
                decideAgain united env useCase prepared >>= maybe (pure (Left stale)) (uncurry saveCommitted)
            result -> pure result


{- | 判断の後に別の記録が加わっていたとき、読み直して一度だけ判断をやり直す（9.5.1）。
同じ識別子・時刻で判断して、確定するイベントが同じになるときだけ返す。違えば、利用者が見て決めた内容と
変わるので確定しない。承認の対象は Tx の内容（親を含む）なので、承認が要る操作もやり直さない（6.25.2）。
-}
decideAgain
    :: OpenBook -> CommandEnv -> UseCase r -> Prepared r -> IO (Maybe (OpenBook, Prepared r))
decideAgain session env useCase prepared =
    (reopenBook session >>= either (pure . Left) uniteBranches) >>= \case
        Right latest
            | not (openedDiverged latest)
            , Right (Settled again) <- judgeUnapproved latest (useCase env (openedState latest))
            , toList (committedEvents again) == toList (committedEvents (preparedTx prepared)) ->
                Just . (latest,) . (`Prepared` again) <$> newSaltSeed
        _ -> pure Nothing


{- | 同期で受け取ってまだ統合していない分岐があれば、記録する前に統合して開き直す（9.11.7）。
統合の順番を待つ間も記帳を断らない。競合があれば分岐のまま返す（記録は自端末の系列に続ける。9.5.2）。
-}
uniteBranches :: OpenBook -> IO (Either StoreError OpenBook)
uniteBranches session
    | openedDiverged session = runExceptT do
        conflict <- ExceptT (mergeIfPossible (openedKeys session) (openedRoot session) (openedPeer session))
        maybe (ExceptT (reopenBook session)) (const (pure session)) conflict
    | otherwise = pure (Right session)


{- | 確定した Tx を、承認・所有の証明に使った内容のまま保存する（6.25.2、9.15.3）。
保存の失敗では帳簿もセッションも変わらない。
-}
saveCommitted :: OpenBook -> Prepared r -> IO (Either Failure (OpenBook, r))
saveCommitted session (Prepared seed c) = do
    saved <-
        measure (openedTiming session) Saving $
            appendKnown
                (openedKeys session)
                seed
                (openedRoot session)
                (openedPeer session)
                (openedStored session)
                (openedTips session)
                (committedTx c)
                (toList (committedEvents c))
                (committedCredentialProofs c)
    pure case saved of
        Left e -> Left (NotSaved e)
        Right (stored, number, digest) ->
            Right
                ( session {
                    openedTips = storedTips stored
                    , openedHistory =
                        Map.insert
                            (txId (committedTx c))
                            (digest, Set.fromList [e | event <- toList (committedEvents c), Just e <- [changedEvidence event]])
                            (openedHistory session)
                    , -- 分岐が残っていれば、判断は自端末の系列だけで行った。見せるのは、相手の系列も合わせた帳簿
                      openedState = if openedDiverged session then storedState stored else committedState c
                    , openedTxHistory =
                        openedTxHistory session
                            <> [(committedTx c, toList (committedEvents c))]
                    , openedAuthors = Map.insert (txId (committedTx c)) (openedPeer session) (openedAuthors session)
                    , openedReport = storedReport stored
                    , openedChecks =
                        TxSealed number (T.take 12 (digestHex digest))
                            : [PendingFound (length pending) | pending@(_ : _) <- [reportPending (storedReport stored)]]
                    , openedStored = stored
                    }
                , committedResponse c
                )
