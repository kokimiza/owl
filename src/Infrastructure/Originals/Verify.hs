-- | 記録した場所の原本の照合。
module Infrastructure.Originals.Verify
    ( verifyOriginals
    , verifySelected
    )
where

import Control.Monad (when)
import Control.Monad.Except (runExceptT, throwError)
import Control.Monad.IO.Class (liftIO)
import Data.Bifunctor (first)

import Application.Command.Storage.VerifyOriginal
import Application.Port.Storage.VerifyOriginal
import Domain.Book (bookEvidence)
import Infrastructure.OpenBook.Session
import Infrastructure.Originals.Operation
import Infrastructure.Originals.Read
import Infrastructure.Storage.Local

import Domain.Evidence qualified as E
import Domain.Storage qualified as S


verifyOriginals
    :: OpenBook -> FilePath -> IO (Either OriginalError (OpenBook, [S.VerificationResult]))
verifyOriginals b disk = verifySelected b disk Nothing Nothing (\_ _ -> pure ())


verifySelected
    :: OpenBook
    -> FilePath
    -> Maybe E.EvidenceId
    -> Maybe S.StorageId
    -> (E.EvidenceId -> S.VerificationResult -> IO ())
    -> IO (Either OriginalError (OpenBook, [S.VerificationResult]))
verifySelected b disk wanted provider progress = runExceptT do
    local <- liftIO (localInput disk)
    let
        tasks =
            [ (e, l)
            | e <- E.findAllEvidence (bookEvidence (openedState b))
            , all (== E.evidenceId e) wanted
            , l <- locationsOf b e
            , all (== S.locationStorage (S.locationInput l)) provider
            ]
    when (null tasks) (throwError NoLocation)
    let
        go session results [] = pure (session, reverse results)
        go session results ((e, l) : rest) = do
            bytes <- liftIO (readLocation session disk local l)
            let
                request =
                    VerifyOriginalRequest (S.locationId l) (E.contentHash e) (first asResult (E.hashContent <$> bytes))
            (saved, result) <- commit (runUseCase session \env st -> verifyOriginal env st request)
            liftIO (progress (E.evidenceId e) result)
            go saved (result : results) rest
    go b [] tasks
