{- | Tx の内容への承認を得る手続き（設計書 6.25.2・6.25.5）。

スマートフォンで確認する手段は呼び出し側が渡す（端末に QR を示す CLI・画面・固定鍵のテスト）。
得た証拠は、渡された手段によらず、ここで登録簿と照らして検証する。
-}
module Infrastructure.Presence
    ( Presence (..)
    , ApprovalRequest (..)
    , ApprovalFailure (..)
    , obtainApproval
    , challengeDigestOf
    , cancellable
    )
where

import Control.Concurrent (forkIO, killThread)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Control.Exception (SomeException, bracket, throwIO, try)
import Control.Monad (void, when)
import Control.Monad.Except (ExceptT (..), liftEither, runExceptT, throwError, withExceptT)
import Data.Bifunctor (first)
import Data.ByteArray.Encoding (Base (Base16), convertToBase)
import Data.ByteString (ByteString)

import Steady.Utf8 qualified as Utf8

import Domain.Actor
    ( ActorClaim (..)
    , ActorCredential
    , ActorId
    , ActorRegistry
    , ApprovedBy
    , OrganizationId
    , PasskeyEvidence
    , approvalCandidates
    , registryOrganization
    )
import Domain.Event (DomainEvent)
import Domain.Shared.Digest (Digest, HashPurpose (..), parseSha256, sha256)
import Domain.Shared.Epoch (Epoch)
import Infrastructure.Passkey (PasskeyFailure (..), verifyApprovalEvidence)


-- | 承認を求める内容。利用者に何を承認するかを示すために、Tx のイベントも渡す。
data ApprovalRequest = ApprovalRequest {
    requestOrganization :: OrganizationId
    , requestDigest :: Digest 'ApprovalPurpose
    , requestApprover :: ActorId
    , requestCredentials :: [ActorCredential]
    , requestEvents :: [DomainEvent]
    }


{- | 本人確認の手段：承認する利用者の希望（この端末の利用者）、方針が求めない操作にも承認を付けるか（@--approve@）、
確かめる手順。
-}
data Presence = Presence {
    presenceActor :: Maybe ActorId
    , presenceAlways :: Bool
    , presenceConfirm :: ApprovalRequest -> IO (Either PasskeyFailure PasskeyEvidence)
    }


-- | 承認を得られなかった理由。帳簿は変わらない。
data ApprovalFailure
    = -- | 本人確認ができなかった（E-ACT-002）
      PresenceFailed PasskeyFailure
    | -- | 承認できる利用者・パスキーがない
      NoApprover
    | -- | 下書きと確定でイベントが変わった
      DraftChanged
    deriving stock (Eq, Show)


-- | スマートフォンで承認を得て、登録簿と照らして検証する。検証できない証拠は承認にしない。
obtainApproval
    :: Presence
    -> ActorRegistry
    -> Epoch
    -> ActorId
    -> Digest 'ApprovalPurpose
    -> [DomainEvent]
    -> IO (Either ApprovalFailure (ActorClaim, ApprovedBy))
obtainApproval presence registry epoch approver digest events = runExceptT do
    let
        credentials = [c | (actor, c) <- approvalCandidates registry epoch, actor == approver]
    when (null credentials) (throwError NoApprover)
    evidence <-
        withExceptT PresenceFailed . ExceptT $
            presenceConfirm
                presence
                (ApprovalRequest (registryOrganization registry) digest approver credentials events)
    approvedBy <-
        liftEither . first (const (PresenceFailed PasskeyCredentialInvalid)) $
            verifyApprovalEvidence registry epoch digest approver evidence
    pure (Approved approver evidence, approvedBy)


{- | 利用者がこの端末でやめられる本人確認。@stopped@ が返ったら 'PasskeyCancelled' にする。

止めるのは本人確認の通信だけで、呼び出し側のスレッドは止めない（確定の保存の途中で中断しない）。
-}
cancellable :: IO () -> IO (Either PasskeyFailure a) -> IO (Either PasskeyFailure a)
cancellable stopped ceremony = do
    done <- newEmptyMVar
    bracket (forkIO (try ceremony >>= putMVar done . Just)) stop \_ ->
        bracket (forkIO (stopped >> putMVar done Nothing)) stop \_ ->
            takeMVar done >>= \case
                Nothing -> pure (Left PasskeyCancelled)
                Just (Left e) -> throwIO (e :: SomeException)
                Just (Right result) -> pure result
    where
        -- 通信の終わりは待たない（外部の呼出しの中では、すぐには止まらないことがある）
        stop = void . forkIO . killThread


{- | チャレンジを、本人確認の手順が受け取るダイジェストの形にする。

ダイジェストの生のバイト列が、そのままチャレンジである。
-}
challengeDigestOf :: ByteString -> Digest p
challengeDigestOf challenge =
    maybe (sha256 challenge) id (parseSha256 (Utf8.decodeUtf8 (convertToBase Base16 challenge)))
