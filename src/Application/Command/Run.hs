{- | 複数の帳簿コマンドを一つの Tx にまとめる（全か無か。NFR-REL-001, INV-014）。

後のコマンドは、前のコマンドのイベントを仮に適用した状態で判断する。
どれか一つでも拒否されれば何も返さない。業務規則はすべてドメインの 'decide' が持つ。
-}
module Application.Command.Run
    ( commitCommands
    , someOf
    , respond
    )
where

import Control.Monad (foldM)
import Data.Bifunctor (first)
import Data.Foldable (for_, toList)
import Data.List.NonEmpty (NonEmpty, nonEmpty)

import Application.Command.Env
import Application.Command.Error
import Domain.Book
    ( BookCommand
    , BookError (..)
    , BookState
    , TxHeader (..)
    , TxLink (..)
    , applyEvent
    , applyTransaction
    , bookActors
    , bookHead
    , bookIdentity
    , bookMembership
    , decide
    )
import Domain.Book.Authorization (authorizeOwnRecord)
import Domain.Book.Settings (BookEvent (..), BookId, bookId)
import Domain.Event (DomainEvent (..))
import Domain.Membership (membershipEpoch)


commitCommands :: CommandEnv -> BookState -> NonEmpty BookCommand -> Either AppError (Committed ())
commitCommands env state commands = do
    (_, reversed) <- first Rejected (foldM step (state, []) (toList commands))
    planned <- maybe (Left NothingToRecord) Right (nonEmpty (reverse reversed))
    book <- maybe (Left (Rejected [])) Right (bookOf planned)
    let
        link = maybe Genesis Follows (bookHead state)
        epoch = membershipEpoch (bookMembership state)
    -- 本人確認を求める操作の権限を、Tx を確定する唯一の入口で確かめる（6.25.5）
    for_ (bookActors state) \registry ->
        first (Rejected . map BookActorError) $
            authorizeOwnRecord (envDraft env) registry epoch (envActor env) link planned (envApproval env)
    let
        header =
            TxHeader {
                txBook = book
                , txId = txIdOf env
                , txLink = link
                , txActor = envActor env
                , txRecordedAt = envRecordedAt env
                }
    committed <- first TransactionRejected (applyTransaction header planned state)
    pure (Committed header planned committed (envCredentialProofs env) ())
    where
        -- 前のコマンドのイベントを仮に適用した状態で、次のコマンドを判断する
        step (provisional, done) command = do
            new <- decide command provisional
            pure (foldl' applyEvent provisional new, foldl' (flip (:)) done new)
        bookOf planned = case bookIdentity state of
            Just existing -> Just (bookId existing)
            Nothing -> createdBook planned


-- | 一括の操作で、対象になったコマンド。一つもなければ、対象にできなかった理由か、対象がないことを示す。
someOf :: [BookError] -> [BookCommand] -> Either AppError (NonEmpty BookCommand)
someOf refused = maybe (Left (if null refused then NothingToRecord else Rejected refused)) Right . nonEmpty


createdBook :: NonEmpty DomainEvent -> Maybe BookId
createdBook planned = case [bookId book | BookEvent (BookCreated book) <- toList planned] of
    book : _ -> Just book
    [] -> Nothing


-- | 確定後の状態から応答を作る（表示形式は確定後の帳簿内で一意になるように決める）。
respond :: Committed () -> (BookState -> r) -> Committed r
respond committed make = make (committedState committed) <$ committed
