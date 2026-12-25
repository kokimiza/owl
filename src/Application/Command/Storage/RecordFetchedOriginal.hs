module Application.Command.Storage.RecordFetchedOriginal (recordFetchedOriginal) where

import Data.List.NonEmpty (NonEmpty (..))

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
                :| ( map WriteStorage connecting
                        <> [WriteStorage (S.RecordVerification verification)]
                   )
            )
    where
        evidence = fetchedEvidence request
        (storage, connecting) = S.connectStorage (freshId 1 env) (fetchedProvider request) (bookStorage state)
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
        verification =
            S.checkContent
                (freshId 3 env)
                location
                now
                (recordedBy env)
                (fetchedExpected request)
                (Right (fetchedObserved request))
