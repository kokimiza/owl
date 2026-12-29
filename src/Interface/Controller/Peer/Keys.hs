{- | コントローラー：復旧コードを使う操作（@owl peer recover@・@owl peer rotate-keys@、設計書 9.8.4・9.8.5）。
判断は基盤層とドメインにあり、ここは復旧コードの入力・スマートフォンでの確認・表示だけを行う。
-}
module Interface.Controller.Peer.Keys
    ( runRecovery
    , runRotation
    )
where

import Control.Monad (unless)
import Control.Monad.Except (ExceptT (..), liftEither, runExceptT, throwError, withExceptT)
import Control.Monad.IO.Class (liftIO)
import Data.Foldable (traverse_)
import Data.Time.Clock (getCurrentTime)
import Data.UUID.Types (UUID)
import System.IO (hFlush, hIsEOF, stderr, stdin)

import Data.List.NonEmpty qualified as NE
import Data.Text.IO qualified as TIO

import Domain.Actor (actorNameIn)
import Domain.Book (TxHeader (..), bookActors, bookMembership)
import Domain.Membership (membershipOrganization, revokedByRecovery)
import Domain.Shared.Actor (declaredUser)
import Domain.Shared.Id (Id (..))
import Infrastructure.OpenBook
import Interface.Catalog.Cli.Maintenance
import Interface.Catalog.Language (Language)
import Interface.Catalog.Token (isApproval)
import Interface.Cli (PasskeyResetInput (..), Subject)
import Interface.Controller.Actor.Enroll (enrollPasskey)
import Interface.Controller.Book.Recovery (askRecoveryCode, confirmRecoveryCode)
import Interface.Controller.Subject (declaredName, openBookAs, resolveActor, withPhone)
import Interface.Presenter.Actor.Manage (failed, presentPasskeyFailure, succeeded)
import Interface.Presenter.Book.Maintenance (Outcome (..))
import Interface.Presenter.Failure (plainLabels, presentFailure)
import Interface.Presenter.Notice (Notice (..))
import Interface.Presenter.Peer.Membership (presentPeerError, recoveryPlan)


{- | 復旧コードで、この端末を新しい Owner として登録し直す。

@--reset-passkey@ なら、その利用者のパスキーの登録を同じ Tx で初期化する（AU7）。新しいパスキーの登録は、
正本を変える前に行う（できなければ何も記録しない）。
-}
runRecovery :: Language -> KeyStore -> UUID -> FilePath -> Maybe PasskeyResetInput -> IO Outcome
runRecovery lang keys peer root wanted = fmap (either id id) . runExceptT $ do
    code <- ExceptT (fmap (either (Left . flip failed 1) Right) (askRecoveryCode lang))
    name <- liftIO declaredName
    opened <- peerStep (openForRecovery keys peer (declaredUser name) root code)
    confirmed <- liftIO (askRecovery opened)
    unless confirmed (throwError (failed (recoveryCancelledText lang) 1))
    reset <- traverse (enroll opened) wanted
    let
        approver = (\(PasskeyReset actor _ _) -> actor) <$> reset
    recovered <- peerStep (recoverOwnership (withPhone lang approver False opened) code reset)
    -- 復旧でコードは使い終える。新しいコードがあれば、保存の後に控え直させる
    codeConfirmed <- liftIO $ case recoveredNextCode recovered of
        Nothing -> pure True
        Just nextCode -> confirmRecoveryCode lang nextCode
    checked <-
        withExceptT
            (\e -> Outcome (presentFailure lang plainLabels (NotSaved e)) 1)
            (ExceptT (getCurrentTime >>= \now -> checkBook keys peer now root))
    let
        done = recoveredVerifiedText lang (checkedTxs checked) : maybe [] (const [passkeyResetText lang]) reset
    pure
        if not codeConfirmed
            then
                let
                    notice =
                        presentFailure lang plainLabels (NotSaved (StoreFailed RecoveryCodeNotConfirmed))
                in
                    Outcome notice {noticeLines = done <> noticeLines notice} 1
            else case recoveredKeysPending recovered of
                Nothing -> succeeded done
                Just problem ->
                    let
                        Outcome notice code' = presentPeerError lang problem
                    in
                        Outcome
                            notice {noticeLines = done <> (recoveredKeysPendingText lang : noticeLines notice)}
                            code'
    where
        peerStep :: IO (Either PeerError a) -> ExceptT Outcome IO a
        peerStep = withExceptT (presentPeerError lang) . ExceptT
        -- 失効する端末と、受け入れられなくなる記録を示してから尋ねる。答えがなければ復旧しない
        askRecovery opened = do
            let
                revoked = revokedByRecovery (Id peer) (bookMembership (openedState opened))
                newest = maximum <$> NE.nonEmpty (map (txRecordedAt . fst) (openedTxHistory opened))
            traverse_ (TIO.hPutStrLn stderr) (recoveryPlan lang peer revoked newest)
            TIO.hPutStr stderr (recoveryProceedText lang)
            hFlush stderr
            ended <- hIsEOF stdin
            if ended then pure False else isApproval <$> TIO.getLine
        enroll opened (PasskeyResetInput target label) = do
            actor <- liftEither (resolveActor lang opened target)
            organization <-
                maybe (throwError (presentPeerError lang PeerNoOrganization)) pure $
                    membershipOrganization (bookMembership (openedState opened))
            let
                shown = actorNameIn (bookActors (openedState opened)) actor
            (new, prove) <-
                withExceptT (presentPasskeyFailure lang) . ExceptT $
                    enrollPasskey lang organization actor shown (maybe shown id label)
            pure (PasskeyReset actor new prove)


runRotation :: Language -> Subject -> KeyStore -> UUID -> FilePath -> IO Outcome
runRotation lang subject keys peer root = fmap (either id id) . runExceptT $ do
    code <- ExceptT (fmap (either (Left . flip failed 1) Right) (askRecoveryCode lang))
    session <- ExceptT (openBookAs lang subject keys peer root)
    (_, version) <- withExceptT (presentPeerError lang) (ExceptT (rotateWithDistribution session code))
    pure (succeeded [keysRotatedText lang (fromIntegral version)])
