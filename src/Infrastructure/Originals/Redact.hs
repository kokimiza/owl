-- | 宣言に従った原本の削除（9.15）。
module Infrastructure.Originals.Redact
    ( Redaction (..)
    , redactOriginalFile
    , eraseLocation
    )
where

import Control.Monad (foldM)
import Control.Monad.Except (runExceptT, throwError)
import Control.Monad.IO.Class (liftIO)
import Data.List.NonEmpty (NonEmpty, nonEmpty)
import Data.Time.Clock (getCurrentTime)
import Eyrie (Store, localStore)
import System.Directory (removeFile)

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T
import Eyrie qualified
import Steady.Utf8 qualified as Utf8

import Application.Command.Evidence.RedactOriginal (redactOriginal)
import Application.Port.Evidence.RedactOriginal (RedactOriginalRequest (..))
import Domain.Authority.Recorded (Name (DeviceName))
import Domain.Book (TxHeader (..), bookRedactions, bookStorage)
import Domain.Book.Erasure
    ( ErasureHold (..)
    , ErasureTarget (..)
    , declaredErasures
    , erasureHolds
    , erasureTarget
    , erasureTx
    )
import Domain.Book.State (bookMembership, bookOriginalErasure, withOriginalErasure)
import Domain.Event (DomainEvent (..))
import Domain.Membership (Member (..), findAllMembers, membershipEpoch)
import Domain.OriginalErasure
import Domain.Redaction (RedactionEvent (..), isRedacted)
import Domain.Shared.Id (Id (..))
import Domain.Storage.Location (LocationId)
import Infrastructure.Lineage.Application (txOf)
import Infrastructure.Lineage.Attesting (principalNamed)
import Infrastructure.Lineage.Chronicle (Chronicle (..))
import Infrastructure.Lineage.KeyRing (Desk)
import Infrastructure.Lineage.OriginalErasure
    ( OriginalErasureCodecError (..)
    , appendLocationErased
    , appendSeal
    , checkErasureCheckpoint
    , loadOriginalErasure
    , peersWithoutSeals
    , sealBodyFor
    )
import Infrastructure.Lineage.Recording (OpenLineage (..))
import Infrastructure.OpenBook.Redaction (pendingRedactions)
import Infrastructure.OpenBook.Session
import Infrastructure.OpenBook.Session.Lineage (deskFor, recordFolder)
import Infrastructure.Originals.Operation
import Infrastructure.Originals.Provider
import Infrastructure.Originals.Read
import Infrastructure.Storage.Local
import Infrastructure.Storage.S3 (deleteObject)
import Infrastructure.Store.BookKey (openLocator)
import Infrastructure.Store.Tx (PendingRedaction (WaitingOriginal))

import Domain.Evidence qualified as E
import Domain.Storage qualified as S


lineageStore :: OpenBook -> Store
lineageStore b = localStore (recordFolder (openedRoot b))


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
        evidenceId = E.evidenceId evidence
        artifact = E.artifactId (E.originalArtifact evidence)
        copies = S.findLocationsOf evidenceId (bookStorage state)
        useCase env st = redactOriginal env st request
        declared = isRedacted artifact (bookRedactions state)
        sealed =
            any
                (\body -> sealEvidence body == evidenceId && sealArtifact body == artifact)
                (sealsOf (bookOriginalErasure state))
    saved <-
        case (declared || sealed, confirmed) of
            (True, _) -> pure b
            (False, True) -> fst <$> commit (runUseCase b useCase)
            (False, False) -> b <$ commit (planUseCase b useCase)
    if not confirmed
        then pure (RedactionPlanned copies)
        else do
            held <- liftIO (originalHolds saved evidenceId)
            case nonEmpty held of
                Just holds -> pure (RedactionWaiting saved holds)
                Nothing -> do
                    (sealedBook, sealBody) <- liftIO (ensureSeal saved evidence) >>= either throwError pure
                    waiting <- liftIO (erasureReceiptHolds sealedBook)
                    case nonEmpty waiting of
                        Just holds -> pure (RedactionWaiting sealedBook holds)
                        Nothing -> do
                            local <- liftIO (localInput disk)
                            outcome <-
                                liftIO
                                    ( foldM
                                        ( \acc locationId -> case acc of
                                            Left failure -> pure (Left failure)
                                            Right current ->
                                                eraseAndAttest disk local evidence sealBody current locationId
                                        )
                                        (Right (sealedBook, []))
                                        (Set.toAscList (sealLocations sealBody))
                                    )
                            (finished, results) <- either throwError pure outcome
                            pure (RedactionDone finished results)


ensureSeal
    :: OpenBook
    -> E.Evidence
    -> IO (Either OriginalError (OpenBook, OriginalErasureSealBody))
ensureSeal b evidence =
    case findExisting of
        [body] -> case (openedRepository b, openedLineage b, openedChronicle b) of
            (Just book, Just lineage, Just chronicle) -> do
                let
                    desk = deskFor (openedKeys b) (openedPeer b) book
                refreshErasureState b lineage chronicle desk >>= \case
                    Left failure -> pure (Left failure)
                    Right refreshed -> pure (Right (refreshed, body))
            _ -> pure (Left (ErasureSealProblem ErasureAttachmentStoreFailure))
        [] -> case (openedRepository b, openedLineage b, openedChronicle b) of
            (Just book, Just lineage, Just chronicle) ->
                case declarationFor of
                    Just (declaration, digest, locations) -> do
                        now <- getCurrentTime
                        let
                            body =
                                sealBodyFor
                                    book
                                    evidenceId
                                    artifact
                                    (E.contentHash evidence)
                                    declaration
                                    digest
                                    locations
                            attestation =
                                OriginalErasureAttestation
                                    (Id (openedPeer b))
                                    (membershipEpoch (bookMembership state))
                                    now
                            seal = OriginalErasureSeal body attestation
                            desk = deskFor (openedKeys b) (openedPeer b) book
                        appendSeal (lineageStore b) desk lineage chronicle seal >>= \case
                            Left failure -> pure (Left (ErasureSealProblem failure))
                            Right updatedLineage ->
                                refreshErasureState b updatedLineage chronicle desk >>= \case
                                    Left failure -> pure (Left failure)
                                    Right updated -> pure (Right (updated, body))
                    Nothing -> pure (Left (ErasureSealProblem ErasureDeclarationMismatch))
            _ -> pure (Left (ErasureSealProblem ErasureAttachmentStoreFailure))
        _ -> pure (Left (ErasureSealProblem ErasureDeclarationMismatch))
    where
        evidenceId = E.evidenceId evidence
        artifact = E.artifactId (E.originalArtifact evidence)
        state = openedState b
        findExisting =
            [ body
            | body <- sealsOf (bookOriginalErasure state)
            , sealEvidence body == evidenceId
            , sealArtifact body == artifact
            ]
        declarationFor = case [ (erasureTx erasure, digest, Set.fromList locations)
                              | erasure <- declaredErasures (openedTxHistory b)
                              , erasureTarget erasure == ErasesOriginal evidenceId
                              , Just digest <- [Map.lookup (erasureTx erasure) (openedHistory b)]
                              , (header, events) <- openedTxHistory b
                              , txId header == erasureTx erasure
                              , RedactionEvent (OriginalRedacted e a _ _ locations) <- events
                              , e == evidenceId
                              , a == artifact
                              ] of
            [one] -> Just one
            _ -> Nothing


refreshErasureState
    :: OpenBook
    -> OpenLineage
    -> Chronicle
    -> Desk
    -> IO (Either OriginalError OpenBook)
refreshErasureState b lineage chronicle desk =
    loadOriginalErasure (lineageStore b) desk lineage chronicle >>= \case
        Left failure -> pure (Left (ErasureSealProblem failure))
        Right erasures ->
            checkErasureCheckpoint desk chronicle erasures >>= \case
                Right verified -> pure (Right (updated verified))
                Left ErasureCheckpointMissing ->
                    pure (Right (updated (unconfirmOriginalErasure erasures)))
                Left failure -> pure (Left (ErasureSealProblem failure))
    where
        updated erasures =
            let
                chronicle' =
                    chronicle {
                        chronicled = withOriginalErasure erasures (chronicled chronicle)
                        }
                state' = chronicled chronicle'
            in
                b {
                    openedLineage = Just lineage
                    , openedChronicle = Just chronicle'
                    , openedState = state'
                    }


erasureReceiptHolds :: OpenBook -> IO [ErasureHold]
erasureReceiptHolds b = case (openedRepository b, openedChronicle b) of
    (Just book, Just chronicle) -> do
        let
            desk = deskFor (openedKeys b) (openedPeer b) book
        missing <- peersWithoutSeals desk chronicle (bookOriginalErasure (openedState b))
        pure (maybe [] (pure . AwaitsErasureSeal) (nonEmpty missing))
    _ -> pure [BranchesRemain]


eraseAndAttest
    :: FilePath
    -> Either StorageError S.StorageInput
    -> E.Evidence
    -> OriginalErasureSealBody
    -> (OpenBook, [(S.StorageLocation, Either StorageError ())])
    -> LocationId
    -> IO (Either OriginalError (OpenBook, [(S.StorageLocation, Either StorageError ())]))
eraseAndAttest disk local evidence body (b, results) locationId =
    case S.findLocation locationId (bookStorage (openedState b)) of
        Nothing -> pure (Left (ErasureLocationUnavailable locationId))
        Just location -> do
            erased <- eraseLocation b disk local evidence location
            case erased of
                Left failure -> pure (Right (b, results <> [(location, Left failure)]))
                Right () ->
                    case (openedRepository b, openedLineage b, openedChronicle b) of
                        (Just book, Just lineage, Just chronicle) -> do
                            now <- getCurrentTime
                            let
                                attestation =
                                    OriginalLocationAttestation
                                        (Id (openedPeer b))
                                        (membershipEpoch (bookMembership (openedState b)))
                                        now
                                completed = OriginalLocationErased (sealId body) locationId attestation
                                desk = deskFor (openedKeys b) (openedPeer b) book
                            appendLocationErased (lineageStore b) desk lineage chronicle body completed >>= \case
                                Left _ -> pure (Right (b, results <> [(location, Left ProviderFailure)]))
                                Right updatedLineage ->
                                    refreshErasureState b updatedLineage chronicle desk >>= \case
                                        Left failure -> pure (Left failure)
                                        Right updated ->
                                            pure (Right (updated, results <> [(location, Right ())]))
                        _ -> pure (Left (ErasureSealProblem ErasureAttachmentStoreFailure))


-- | 宣言した原本の実体を、まだ消せない理由。
originalHolds :: OpenBook -> E.EvidenceId -> IO [ErasureHold]
originalHolds b evidence = case (openedLineage b, openedChronicle b, openedRepository b) of
    (Just (OpenLineage r _), Just chronicle, Just _) -> do
        heard <- Eyrie.heardWitnesses r
        let
            witnessed = case heard of
                Left _ -> Map.empty
                Right summaries ->
                    Map.fromList
                        [ (memberPeer member, Set.map txOf (Eyrie.testifiedHeads summary))
                        | member <- findAllMembers (bookMembership (chronicled chronicle))
                        , memberRevokedAt member == Nothing
                        , Just principal <- [principalNamed r (DeviceName (memberPeer member))]
                        , Just summary <- [Map.lookup principal summaries]
                        ]
            history = transcript chronicle
            declarations = declaredErasures history
        pure $
            concat
                [ erasureHolds
                    (Id (openedPeer b))
                    witnessed
                    history
                    (openedDiverged b)
                    (chronicled chronicle)
                    declaration
                | declaration <- declarations
                , ErasesOriginal evidence' <- [erasureTarget declaration]
                , evidence' == evidence
                ]
    _ -> do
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
                            | Right locator <- Utf8.decodeUtf8' sealed ->
                                storageIO (removeFile (locatedPath disk locator))
                        _ -> pure (Left ProviderFailure)
    where
        input = S.locationInput location
        name = objectName (S.locationEvidence input) (S.locationArtifact input)
