{- | コントローラー：最初の利用者の登録（@owl actor setup@・@owl init@ の続き、設計書 6.25.8）とサインイン。

登録と最初のパスキーは、復旧コードで認めて一つの記録にする。方針・サインインは別の記録なので、
途中で止まることがある。済んだところまでを必ず示し、もう一度実行すれば続きから進む。
復旧コードは使うたびに新しくなるので、保存の後に新しいコードを書き留めたことを確かめる。
-}
module Interface.Controller.Actor.Setup
    ( Setup (..)
    , setupActor
    , askSetup
    , signIn
    , rememberActor
    )
where

import Data.Bifunctor (bimap)
import Data.Text (Text)
import Data.Time.Format.ISO8601 (iso8601Show)

import Data.Text qualified as T
import Data.UUID.Types qualified as UUID

import Application.Command.Actor.Manage (addCredential, changeApprovalPolicy, registerFirstOwner)
import Domain.Actor
    ( ActorId
    , ApprovalPolicy (ApprovalRequired)
    , actorNameIn
    )
import Domain.Actor.Approval (ActorClaim (Registered))
import Domain.Book (bookActors, bookMembership)
import Domain.Membership (membershipOrganization)
import Domain.Shared.Actor (Actor (User))
import Domain.Shared.Id (Id (..), displayId)
import Infrastructure.OpenBook hiding (ApprovalRequired)
import Interface.Catalog.Cli.Actor
import Interface.Catalog.Language (Language)
import Interface.Catalog.Token (isApproval)
import Interface.Controller.Actor.Enroll (enrollPasskey)
import Interface.Controller.Book.Recovery (askRecoveryCode, confirmRecoveryCode)
import Interface.Controller.Subject (withPhone)
import Interface.Preferences (loadChosenPreferences, saveDefaultActor, sessionLength)
import Interface.Presenter.Actor.Manage
import Interface.Presenter.Book.Maintenance (Outcome (..))
import Interface.Presenter.Failure (plainLabels, presentFailure)
import Interface.Presenter.Notice (Notice (..))
import Interface.Presenter.Preferences.Settings (presentPreferencesError)
import Query.ActorView (ActorView (..), actorViews)


-- | 最初の利用者について行うこと。
data Setup = Setup {
    setupName :: Text
    , setupPasskey :: Bool
    , setupLabel :: Maybe Text
    , setupPolicy :: Bool
    -- ^ 重要な操作に承認を求める（パスキーを登録したときだけ）
    , setupSignIn :: Bool
    , setupRecoveryCode :: Maybe RecoveryCode
    -- ^ 帳簿を作った直後で、手元にある復旧コード。なければ端末で尋ねる
    }
    deriving stock Show


-- | 名前・パスキー・方針を順に尋ねる。名前が空なら 'Nothing'（飛ばす）。
askSetup :: Language -> (Text -> IO Text) -> IO (Maybe Setup)
askSetup lang ask = do
    name <- T.strip <$> ask (setupAskNameText lang)
    if T.null name
        then pure Nothing
        else do
            passkey <- isApproval <$> ask (setupAskPasskeyText lang)
            policy <- if passkey then isApproval <$> ask (setupAskPolicyText lang) else pure False
            pure (Just (Setup name passkey Nothing policy passkey Nothing))


setupActor :: Language -> OpenBook -> Setup -> IO Outcome
setupActor lang session wanted = case actorViews (openedState session) of
    [] -> registerFirst
    -- 登録だけ済んで止まったところから続ける
    [only]
        | actorViewName only == name
        , null (actorViewCredentials only)
        , setupPasskey wanted ->
            withPasskey session (actorViewId only) []
    _ -> pure (failed (setupAlreadyText lang) 1)
    where
        name = setupName wanted
        label = maybe name id (setupLabel wanted)
        registerFirst = do
            actor <- newActorId
            enrolled <-
                if setupPasskey wanted
                    then enrollFirst session actor
                    else pure (Right (Nothing, noProof))
            case enrolled of
                Left outcome -> pure outcome
                Right (credential, prove) ->
                    withRecoveryCode \code ->
                        runRecoveryUseCase
                            session
                            code
                            prove
                            (\env state -> registerFirstOwner env state actor name credential)
                            >>= \case
                                Left failure -> pure (Left (presentActorFailure lang failure))
                                Right (registered, nextCode, ()) -> do
                                    remembered <- rememberActor lang name actor
                                    let
                                        done =
                                            setupDoneText lang name (displayId actor)
                                                : remembered
                                                    <> [passkeyAddedText lang label, setupSpareText lang]
                                    confirmed <- confirmRecoveryCode lang nextCode
                                    if confirmed
                                        then
                                            Right
                                                <$> if setupPasskey wanted
                                                    then withPolicy registered actor done
                                                    else pure (succeeded done)
                                        else pure (Left (notConfirmed done))
        enrollFirst book actor =
            case membershipOrganization (bookMembership (openedState book)) of
                Nothing -> pure (Left (failed (noOrganizationText lang) 1))
                Just org ->
                    enrollPasskey lang org actor name label >>= \case
                        Left failure -> pure (Left (presentPasskeyFailure lang failure))
                        Right (new, prove) -> pure (Right (Just new, prove))
        withRecoveryCode run = case setupRecoveryCode wanted of
            Just code -> either id id <$> run code
            Nothing ->
                askRecoveryCode lang >>= \case
                    Left message -> pure (failed message 1)
                    Right code -> either id id <$> run code
        notConfirmed done =
            after
                (Outcome (presentFailure lang plainLabels (NotSaved (StoreFailed RecoveryCodeNotConfirmed))) 1)
                done
        withPasskey book actor done =
            addFirstPasskey lang (setupRecoveryCode wanted) book actor name label
                >>= following done \added ->
                    withPolicy added actor (done <> [passkeyAddedText lang label, setupSpareText lang])
        withPolicy book actor done
            | not (setupPolicy wanted) = withSignIn book actor done
            | otherwise =
                fmap (bimap (presentActorFailure lang) fst) (requireApproval book actor)
                    >>= following done \required -> withSignIn required actor (done <> [policyRequiredDoneText lang])
        withSignIn book actor done
            | not (setupSignIn wanted) = pure (succeeded done)
            | otherwise = (`after` done) <$> signIn lang book actor
        -- 足したばかりのパスキーで承認する。適用後の Epoch なので使える
        requireApproval book actor =
            runUseCase
                (withPhone lang (Just actor) True book)
                (\env state -> changeApprovalPolicy env state ApprovalRequired)
        following done next = either (pure . (`after` done)) next
        noProof _ _ = pure (Left PasskeyCredentialInvalid)


-- | 済んだことの行を、結果の前に示す。
after :: Outcome -> [Text] -> Outcome
after (Outcome notice code) done = Outcome notice {noticeLines = done <> noticeLines notice} code


{- | 最初のパスキーを登録し、所有の証明とともに足す（AU12・AU13）。

まだ承認できるパスキーがないので、復旧コードで認める。保存の後に、新しいコードを確かめる。
-}
addFirstPasskey
    :: Language
    -> Maybe RecoveryCode
    -> OpenBook
    -> ActorId
    -> Text
    -> Text
    -> IO (Either Outcome OpenBook)
addFirstPasskey lang known session actor name label =
    case membershipOrganization (bookMembership (openedState session)) of
        Nothing -> pure (Left (failed (noOrganizationText lang) 1))
        Just org ->
            enrollPasskey lang org actor name label >>= \case
                Left failure -> pure (Left (presentPasskeyFailure lang failure))
                Right (new, prove) -> do
                    code <- case known of
                        Just code -> pure (Right code)
                        Nothing -> askRecoveryCode lang
                    case code of
                        Left message -> pure (Left (failed message 1))
                        Right code' ->
                            runRecoveryUseCase
                                session {openedActor = User (Registered actor)}
                                code'
                                prove
                                (\env state -> addCredential env state actor new)
                                >>= \case
                                    Left failure -> pure (Left (presentActorFailure lang failure))
                                    Right (added, nextCode, ()) ->
                                        confirmRecoveryCode lang nextCode >>= \confirmed ->
                                            pure
                                                if confirmed
                                                    then Right added
                                                    else
                                                        Left
                                                            ( Outcome
                                                                ( presentFailure
                                                                    lang
                                                                    plainLabels
                                                                    (NotSaved (StoreFailed RecoveryCodeNotConfirmed))
                                                                )
                                                                1
                                                            )


-- | スマートフォンで本人確認してサインインし、この端末の既定の利用者にする。
signIn :: Language -> OpenBook -> ActorId -> IO Outcome
signIn lang session actor = do
    (chosen, _) <- loadChosenPreferences
    beginSession (phoneSignIn passkeyOptions) (sessionLength chosen) session actor >>= \case
        Left failure -> pure (presentActorFailure lang failure)
        Right (_, local) -> do
            let
                name = actorNameIn (bookActors (openedState session)) actor
            remembered <- rememberActor lang name actor
            pure
                ( succeeded
                    (signInDoneText lang name (T.pack (iso8601Show (localSessionExpiresAt local))) : remembered)
                )


-- | この端末の既定の利用者として覚え、その結果（覚えられなければ理由）を返す。
rememberActor :: Language -> Text -> ActorId -> IO [Text]
rememberActor lang name (Id actor) =
    either (noticeLines . presentPreferencesError lang) (const [defaultSavedText lang name])
        <$> saveDefaultActor (UUID.toText actor)
