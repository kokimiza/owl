module Application.Port.Evidence.ImportOriginal (ImportOriginalRequest (..)) where

import Domain.Evidence qualified as E
import Domain.Storage qualified as S


data ImportOriginalRequest
    = ImportOriginalRequest E.EvidenceId E.EvidenceInput E.DocumentFields S.StorageInput S.SealedLocator
