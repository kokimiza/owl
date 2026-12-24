module Application.Command.Storage.VerifyOriginal (verifyOriginal) where

import Data.List.NonEmpty (NonEmpty (..))

import Application.Command.Env
import Application.Command.Error (AppError)
import Application.Command.Run (commitCommands)
import Application.Port.Storage.VerifyOriginal
import Domain.Book (BookCommand (..), BookState)

import Domain.Storage qualified as S


verifyOriginal
    :: CommandEnv -> BookState -> VerifyOriginalRequest -> Either AppError (Committed S.VerificationResult)
verifyOriginal env state (VerifyOriginalRequest location expected observed) =
    fmap (result <$) $
        commitCommands
            env
            state
            ( WriteStorage (S.RecordAvailability location availability now)
                :| [ check 1 S.StorageObjectExists "local/existence" existence
                   , check 2 S.StorageObjectReadable "local/read" readable
                   , WriteStorage (S.RecordVerification verification)
                   ]
            )
    where
        now = envRecordedAt env
        availability = either (const S.Unknown) (const S.Online) observed
        -- 読み出せた原本は存在する。読取エラーだけでは不在と断定できない。
        readable = either id (const S.Passed) observed
        existence = case readable of
            S.Passed -> S.Passed
            S.Failed S.ObjectNotFound -> readable
            _ -> S.NotPerformed "ExistenceUnknown"
        check i kind method outcome =
            WriteStorage
                ( S.RecordVerification
                    (S.Verification (freshId i env) location kind now (recordedBy env) method Nothing Nothing outcome)
                )
        result = case observed of
            Left failure -> failure
            Right actual
                | actual == expected -> S.Passed
                | otherwise -> S.Failed S.HashMismatch
        verification =
            S.Verification
                (freshId 3 env)
                location
                S.ContentHashVerified
                now
                (recordedBy env)
                "sha256/evidence/1"
                (Just expected)
                (either (const Nothing) Just observed)
                result
