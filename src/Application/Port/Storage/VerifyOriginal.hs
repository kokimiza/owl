module Application.Port.Storage.VerifyOriginal (VerifyOriginalRequest (..)) where

import Domain.Evidence (ContentHash)

import Domain.Storage qualified as S


data VerifyOriginalRequest
    = VerifyOriginalRequest S.LocationId ContentHash (Either S.VerificationResult ContentHash)
