module Application.Command.Storage.RecordFetchedOriginal (recordFetchedOriginal) where

import Data.Foldable (find)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (isNothing)

import Application.Command.Env
import Application.Command.Error (AppError)
import Application.Command.Run (commitCommands)
import Application.Port.Storage.RecordFetchedOriginal
import Domain.Book (BookCommand (..), BookState, bookEvidence, bookStorage)

import Domain.Evidence qualified as E
import Domain.Storage qualified as S


recordFetchedOriginal
    :: CommandEnv
    -> BookState
    -> RecordFetchedOriginalRequest
    -> Either AppError (Committed S.LocationId)
recordFetchedOriginal env state request =
    fmap (location <$) $
        commitCommands
            env
            state
            ( WriteStorage (S.RegisterLocation location details now)
                :| ( [WriteStorage (S.RegisterStorage storage provider) | isNothing existing]
                        <> [WriteStorage (S.RecordVerification verification)]
                   )
            )
    where
        evidence = fetchedEvidence request
        provider = fetchedProvider request
        existing =
            find
                ((== S.identity provider) . S.identity . S.storageInput)
                (S.findAllStorage (bookStorage state))
        storage = maybe (freshId 1 env) S.storageId existing
        location = freshId 2 env
        now = envRecordedAt env
        artifact =
            maybe
                (freshId 4 env)
                (E.artifactId . E.originalArtifact)
                (E.findEvidence evidence (bookEvidence state))
        details =
            S.LocationInput
                evidence
                artifact
                storage
                (fetchedLocator request)
                (fetchedCustodian request)
                0
        result
            | fetchedObserved request == fetchedExpected request = S.Passed
            | otherwise = S.Failed S.HashMismatch
        verification =
            S.Verification
                (freshId 3 env)
                location
                S.ContentHashVerified
                now
                (recordedBy env)
                "sha256/evidence/1"
                (Just (fetchedExpected request))
                (Just (fetchedObserved request))
                result
