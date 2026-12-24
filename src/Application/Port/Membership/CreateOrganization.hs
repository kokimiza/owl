-- | 組織の作成（6.22.5）。帳簿の作成と同時が通常で、組織のない既存の帳簿では最初の端末が作る。
module Application.Port.Membership.CreateOrganization
    ( CreateOrganizationResponse (..)
    )
where

import Domain.Membership (OrganizationId)


newtype CreateOrganizationResponse = CreateOrganizationResponse {
    responseOrganization :: OrganizationId
    }
    deriving stock (Eq, Show)
