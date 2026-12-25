module Application.Command.Storage.VerifyOriginal (verifyOriginal) where

import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty (..))

import Data.List.NonEmpty qualified as NE

import Application.Command.Env
import Application.Command.Error (AppError)
import Application.Command.Run (commitCommands)
import Application.Port.Storage.VerifyOriginal
import Domain.Book (BookCommand (..), BookState)

import Domain.Storage qualified as S


verifyOriginal
    :: CommandEnv -> BookState -> VerifyOriginalRequest -> Either AppError (Committed S.VerificationResult)
verifyOriginal env state (VerifyOriginalRequest location expected observed) =
    (S.verificationResult (NE.last (S.readVerifications checked)) <$)
        <$> commitCommands
            env
            state
            ( WriteStorage (S.RecordAvailability location (S.readAvailability checked) now)
                :| map (WriteStorage . S.RecordVerification) (toList (S.readVerifications checked))
            )
    where
        now = envRecordedAt env
        checked =
            S.checkRead
                (freshId 1 env, freshId 2 env, freshId 3 env)
                location
                now
                (recordedBy env)
                expected
                observed
