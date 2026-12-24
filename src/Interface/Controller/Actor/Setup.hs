{- | コントローラー：最初の利用者の登録（@owl actor setup@・@owl init@ の続き、設計書 6.25.8）とサインイン。

登録・パスキー・方針・サインインは別の記録なので、途中で止まることがある。済んだところまでを必ず示し、
もう一度実行すれば続きから進む。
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

import Application.Command.Actor.Manage (addCredential, changeApprovalPolicy, registerActor)
import Domain.Actor
    ( ActorId
    , ActorRole (Owner)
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
import Interface.Controller.Subject (withPhone)
import Interface.Preferences (loadChosenPreferences, saveDefaultActor, sessionLength)
import Interface.Presenter.Actor.Manage
import Interface.Presenter.Book.Maintenance (Outcome (..))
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
    }
    deriving stock (Eq, Show)


-- | 名前・パスキー・方針を順に尋ねる。名前が空なら 'Nothing'（飛ばす）。
askSetup :: Language -> (Text -> IO Text) -> IO (Maybe Setup)
askSetup lang ask = do
    name <- T.strip <$> ask (setupAskNameText lang)
    if T.null name
        then pure Nothing
        else do
            passkey <- isApproval <$> ask (setupAskPasskeyText lang)
            policy <- if passkey then isApproval <$> ask (setupAskPolicyText lang) else pure False
            pure (Just (Setup name passkey Nothing policy passkey))


setupActor :: Language -> OpenBook -> Setup -> IO Outcome
setupActor lang session wanted = case actorViews (openedState session) of
    [] ->
        runUseCase session (\env state -> registerActor env state name Owner) >>= \case
            Left failure -> pure (presentActorFailure lang failure)
            Right (registered, actor) -> do
                remembered <- rememberActor lang name actor
                withPasskey registered actor (setupDoneText lang name (displayId actor) : remembered)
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
        withPasskey book actor done
            | not (setupPasskey wanted) = pure (succeeded done)
            | otherwise =
                addFirstPasskey lang book actor name label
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


-- | 済んだことの行を、結果の前に示す。
after :: Outcome -> [Text] -> Outcome
after (Outcome notice code) done = Outcome notice {noticeLines = done <> noticeLines notice} code


-- | 最初のパスキーを登録し、所有の証明とともに足す（AU12・AU13）。
addFirstPasskey
    :: Language -> OpenBook -> ActorId -> Text -> Text -> IO (Either Outcome OpenBook)
addFirstPasskey lang session actor name label =
    case membershipOrganization (bookMembership (openedState session)) of
        Nothing -> pure (Left (failed (noOrganizationText lang) 1))
        Just org ->
            enrollPasskey lang org actor name label >>= \case
                Left failure -> pure (Left (presentPasskeyFailure lang failure))
                Right (new, prove) ->
                    bimap (presentActorFailure lang) fst
                        <$> runProofUseCase
                            session {openedActor = User (Registered actor)}
                            prove
                            (\env state -> addCredential env state actor new)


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
