-- | 組織の作成（6.22.5）。組織のない既存の帳簿で、Root 鍵を持つ最初の端末が Owner になる。
module Application.Command.Membership.CreateOrganization
    ( createOrganization
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Application.Port.Membership.CreateOrganization
import Domain.Book (BookCommand (..), BookError (..), BookState)
import Domain.Membership
    ( MembershipCommand (..)
    , MembershipContext (..)
    , OrganizationFounder (..)
    )


createOrganization
    :: CommandEnv -> BookState -> Either AppError (Committed CreateOrganizationResponse)
createOrganization env state = do
    founder <- maybe (Left (Rejected [FounderUnavailable])) Right (envFounder env)
    let
        context = MembershipContext (envPeer env) (envRecordedAt env) False
        org = freshId 1 env
    committed <-
        commitCommands
            env
            state
            ( WriteMembership
                context
                ( CreateOrganization
                    org
                    (founderRootKey founder)
                    (founderPeer founder)
                    (founderSigningKey founder)
                    (founderExchangeKey founder)
                )
                :| []
            )
    pure (CreateOrganizationResponse org <$ committed)
