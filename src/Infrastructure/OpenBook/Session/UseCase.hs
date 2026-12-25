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
import Data.Bifunctor (first)
import Data.Foldable (toList)

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T

import Application.Command.Env (Committed (..))
import Domain.Book (TxHeader (..))
import Domain.Shared.Digest (digestHex)
import Infrastructure.OpenBook.Session.State
import Infrastructure.OpenBook.Session.UseCase.Prepare
import Infrastructure.Store.Tx (LoadReport (..), StoreError (..), StoredBook (..), appendKnown)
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
    prepared <- ExceptT (prepareUseCase united useCase)
    ExceptT (saveCommitted united prepared)


{- | 同期で受け取ってまだ統合していない分岐があれば、記録する前に統合して開き直す（9.11.7）。
統合の順番を待つ間も記帳を断らない。競合があれば分岐のまま返す（記録は 'Diverged' で断る）。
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
                    openedTips = [txId (committedTx c)]
                    , openedHistory =
                        Map.insert
                            (txId (committedTx c))
                            (digest, Set.fromList [e | event <- toList (committedEvents c), Just e <- [changedEvidence event]])
                            (openedHistory session)
                    , openedState = committedState c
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
