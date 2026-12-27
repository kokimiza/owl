-- | 宣言に従った原本の削除（9.15）。
module Infrastructure.Originals.Redact
    ( Redaction (..)
    , redactOriginalFile
    , eraseLocation
    )
where

import Control.Monad (forM)
import Control.Monad.Except (runExceptT)
import Control.Monad.IO.Class (liftIO)
import Data.List.NonEmpty (NonEmpty, nonEmpty)
import System.Directory (removeFile)

import Data.Text qualified as T
import Data.Text.Encoding qualified as TE

import Application.Command.Evidence.RedactOriginal (redactOriginal)
import Application.Port.Evidence.RedactOriginal (RedactOriginalRequest (..))
import Domain.Book (bookRedactions, bookStorage)
import Domain.Redaction (isRedacted)
import Infrastructure.OpenBook.Redaction (ErasureHold, pendingRedactions)
import Infrastructure.OpenBook.Session
import Infrastructure.Originals.Operation
import Infrastructure.Originals.Provider
import Infrastructure.Originals.Read
import Infrastructure.Storage.Local
import Infrastructure.Storage.S3 (deleteObject)
import Infrastructure.Store.BookKey (openLocator)
import Infrastructure.Store.Tx (PendingRedaction (WaitingOriginal))

import Domain.Evidence qualified as E
import Domain.Storage qualified as S


-- | 原本の例外的な削除の結果。所在ごとに、消せたか、消せなかった理由を持つ。
data Redaction
    = -- | 確認の前。まだ記録も削除もしていない
      RedactionPlanned [S.StorageLocation]
    | -- | 宣言は記録したが、実体はまだ消せない（9.15.4）
      RedactionWaiting OpenBook (NonEmpty ErasureHold)
    | RedactionDone OpenBook [(S.StorageLocation, Either StorageError ())]


{- | 証憑の原本を削除する（設計書 9.15.2、DEC-022）。@confirmed@ でなければ、許されるかの判断と対象の所在だけを返す。

削除の宣言を先に保存し、有効な端末のすべてが宣言を受け取ったと確かめてから実体を消す（9.15.4）。まだなら、
理由を返して実体を残す。宣言した時点で所在は外れるので、原本は開けない。途中で止まっても宣言は残り、同じ操作をやり直せば残った写しを消す
（宣言は二度記録しない。ほかの端末の写しも、その端末でのやり直しで消す）。
消すのは、所在から読んで内容のハッシュが一致したものだけ。同じ場所に置き換わった別のファイルは消さない。
-}
redactOriginalFile
    :: OpenBook
    -> FilePath
    -> Bool
    -> E.Evidence
    -> RedactOriginalRequest
    -> IO (Either OriginalError Redaction)
redactOriginalFile b disk confirmed evidence request = runExceptT do
    let
        state = openedState b
        copies = S.findLocationsOf (E.evidenceId evidence) (bookStorage state)
        useCase env st = redactOriginal env st request
        declared = isRedacted (E.artifactId (E.originalArtifact evidence)) (bookRedactions state)
    saved <-
        case (declared, confirmed) of
            (True, _) -> pure b
            (False, True) -> fst <$> commit (runUseCase b useCase)
            (False, False) -> b <$ commit (planUseCase b useCase)
    if confirmed
        then do
            held <- liftIO (originalHolds saved (E.evidenceId evidence))
            case nonEmpty held of
                Just holds -> pure (RedactionWaiting saved holds)
                Nothing -> do
                    local <- liftIO (localInput disk)
                    RedactionDone saved
                        <$> liftIO (forM copies \l -> (l,) <$> eraseLocation saved disk local evidence l)
        else pure (RedactionPlanned copies)


-- | 宣言した原本の実体を、まだ消せない理由。
originalHolds :: OpenBook -> E.EvidenceId -> IO [ErasureHold]
originalHolds b evidence = do
    waiting <- pendingRedactions b
    pure (concat [holds | (WaitingOriginal e, holds) <- waiting, e == evidence])


-- | 一つの所在の実体を消す。既になければ成功とみなす。
eraseLocation
    :: OpenBook
    -> FilePath
    -> Either StorageError S.StorageInput
    -> E.Evidence
    -> S.StorageLocation
    -> IO (Either StorageError ())
eraseLocation b disk local evidence location =
    readLocation b disk local location >>= \case
        Left ObjectMissing -> pure (Right ())
        Left problem -> pure (Left problem)
        Right bytes
            | E.hashContent bytes /= E.contentHash evidence -> pure (Left BadHash)
            | otherwise -> case S.findStorage (S.locationStorage input) (bookStorage (openedState b)) of
                Just provider
                    | S.providerType (S.storageInput provider) == S.ObjectStorage ->
                        withS3 b provider \transport config credentials now ->
                            deleteObject transport config credentials now (T.pack name)
                _ ->
                    openLocator b (S.locationLocator input) >>= \case
                        Just sealed
                            | Right locator <- TE.decodeUtf8' sealed ->
                                storageIO (removeFile (locatedPath disk locator))
                        _ -> pure (Left ProviderFailure)
    where
        input = S.locationInput location
        name = objectName (S.locationEvidence input) (S.locationArtifact input)
