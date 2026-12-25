{- | プレゼンター：利用者と本人確認（@owl actor@・@signin@・@signout@・@whoami@）。

主体の段（名乗り・登録・サインイン・承認）を混ぜて示さない（AU6）。
登録しただけの利用者を本人確認済みのように見せない。
-}
module Interface.Presenter.Actor.Manage
    ( presentActors
    , presentActorFailure
    , presentPasskeyFailure
    , presentApprovalRequest
    , roleText
    , policyText
    , succeeded
    , failed
    )
where

import Data.Text (Text)

import Domain.Actor (ActorRole (..), ApprovalPolicy (..))
import Domain.Event (DomainEvent)
import Domain.Shared.Epoch (Epoch (..))
import Domain.Shared.Id (displayId)
import Infrastructure.OpenBook (ApprovalFailure (..), Failure (..), PasskeyFailure)
import Interface.Catalog.Cli.Actor
import Interface.Catalog.Event (eventNameText)
import Interface.Catalog.Language (Language)
import Interface.Presenter.Book.Maintenance (Outcome (..))
import Interface.Presenter.Failure (plainLabels, presentFailure)
import Interface.Presenter.History.Log (joinTexts)
import Interface.Presenter.Notice (Notice (..), Tone (..))
import Query.ActorView (ActorView (..), CredentialView (..))
import Query.Log (eventNames)


succeeded :: [Text] -> Outcome
succeeded messages = Outcome (Notice Succeeded messages) 0


failed :: Text -> Int -> Outcome
failed message code = Outcome (Notice Failed [message]) code


roleText :: Language -> Maybe ActorRole -> Text
roleText lang = \case
    Just Owner -> roleOwnerText lang
    Just Member -> roleMemberText lang
    Nothing -> roleNoneText lang


policyText :: Language -> ApprovalPolicy -> Text
policyText lang = \case
    ApprovalRequired -> policyRequiredText lang
    ApprovalOptional -> policyOptionalText lang


presentActors :: Language -> Epoch -> ApprovalPolicy -> [ActorView] -> Outcome
presentActors lang (Epoch epoch) policy actors
    | null actors = succeeded [noActorsText lang]
    | otherwise =
        succeeded
            ( actorsHeadingText lang (fromIntegral epoch) (policyText lang policy)
                : concatMap actorLines actors
            )
    where
        actorLines actor =
            actorLineText
                lang
                (displayId (actorViewId actor))
                (actorViewName actor)
                (roleText lang (actorViewRole actor))
                ( if actorViewActive actor
                    then stateActiveText lang
                    else stateRetiredText lang
                )
                : map credentialLine (actorViewCredentials actor)
        credentialLine credential =
            credentialLineText
                lang
                (credentialViewLabel credential)
                ( if credentialViewActive credential
                    then credentialActiveText lang
                    else credentialRevokedText lang
                )


presentActorFailure :: Language -> Failure -> Outcome
presentActorFailure lang failure = Outcome (presentFailure lang plainLabels failure) 1


-- | パスキーの登録・サインインの確認ができなかった理由。
presentPasskeyFailure :: Language -> PasskeyFailure -> Outcome
presentPasskeyFailure lang = presentActorFailure lang . Unapproved . PresenceFailed


-- | スマートフォンでの確認の前に示す、承認の対象（6.25.5）。
presentApprovalRequest :: Language -> [DomainEvent] -> [Text]
presentApprovalRequest lang events =
    approvalNeededText lang
        : [ approvalContentText lang (joinTexts lang (map (eventNameText lang) (eventNames events)))
          | not (null events)
          ]
