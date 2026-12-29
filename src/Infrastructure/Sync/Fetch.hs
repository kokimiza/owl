{- | 原本の明示的な取得の実行（@owl evidence fetch@、設計書 9.11.8）。

hushway をこの取得のためだけに起動し（待ち受けは空きポート）、認証済みの相手に
区切りごとに原本を求め、復号して組み立て、ContentHash を照合してから自端末の
保存先へ書き、所在と検証を記録する。原本は自動では複製しない。相手が原本を
持っていなければ、次の認証済み候補に続き（取得済みの位置）から求める。
-}
module Infrastructure.Sync.Fetch
    ( FetchError (..)
    , FetchResult (..)
    , fetchOriginal

      -- * 区切りの組み立て（純粋）
    , EvidenceAssembly
    , emptyEvidenceAssembly
    , addEvidenceChunk
    , assemblyNextOffset
    , assemblyTotal
    , assemblyComplete
    , assemblyBytes
    )
where

import Control.Concurrent.Chan (newChan, writeChan)
import Control.Concurrent.MVar (newEmptyMVar, tryPutMVar)
import Control.Monad (void)
import Data.IORef (newIORef)
import Data.Maybe (fromMaybe, isNothing)
import Data.Text (Text)
import Data.UUID.Types (UUID)

import Data.ByteString qualified as BS
import Data.Set qualified as Set

import Domain.Actor (subjectNameIn)
import Domain.Book (bookActors, bookEvidence, bookMembership)
import Domain.Membership
    ( Permission (RetrieveEvidence)
    , findAllMembers
    , hasPermissionAt
    , memberPeer
    , memberRevokedAt
    , membershipEpoch
    , membershipOrganization
    )
import Domain.Shared.Actor (Actor)
import Domain.Shared.Id (Id (..), Kind (KPeer))
import Infrastructure.Crypto.KeyStore (KeyStore)
import Infrastructure.Engine (EngineConfig (..), EngineEvents (..), SyncHandler (..), withEngine)
import Infrastructure.Ipc.Message (Address, Discovery (..), anyIpv4, parseAddress, unspecifiedFor)
import Infrastructure.Membership (membershipAuthenticator)
import Infrastructure.OpenBook.Session (OpenBook (..), openBook)
import Infrastructure.Originals
    ( OriginalError (..)
    , defaultDisk
    , readLocalOriginal
    , recordFetchedOriginalFile
    )
import Infrastructure.Presence (Presence)
import Infrastructure.Sync.Fetch.Assembly
import Infrastructure.Sync.Fetch.Transfer
import Infrastructure.Sync.Fetch.Type
import Infrastructure.Sync.Handler (bookSyncHandler, discoveryValue)

import Domain.Evidence qualified as E


{- | 原本を取得する。実行ファイル・鍵の置き場・この端末・主体・帳簿・
保存先（省略時は帳簿の @originals/@）・証憑・取得先（省略時は認証できた候補）・
接続先アドレスの順。自端末の保存先に既にあれば、通信せずにその旨を返す。
-}
fetchOriginal
    :: FilePath
    -> KeyStore
    -> UUID
    -> Actor
    -> Maybe Presence
    -- ^ 記録への承認を得る手段（6.25.5）
    -> FilePath
    -> Maybe FilePath
    -> E.EvidenceId
    -> Maybe (Id 'KPeer)
    -> [Text]
    -> IO (Either FetchError FetchResult)
fetchOriginal exe keys peer actor presence root directory evidenceId wanted dialTexts =
    case traverse parseAddress dialTexts of
        Nothing -> pure (Left (FetchBadAddress (firstBad dialTexts)))
        Just dials ->
            openBook keys peer actor root >>= \case
                Left err -> pure (Left (FetchStore err))
                Right session
                    | isNothing (openedRepository session) -> pure (Left FetchNoBook)
                    | isNothing (E.findEvidence evidenceId (bookEvidence (openedState session))) ->
                        pure (Left (FetchEvidenceNotFound evidenceId))
                    | otherwise -> do
                        let
                            disk = fromMaybe (defaultDisk session) directory
                        local <- readLocalOriginal session disk evidenceId
                        case local of
                            Just bytes ->
                                pure
                                    ( Right
                                        ( FetchResult
                                            evidenceId
                                            Nothing
                                            (BS.length bytes)
                                            True
                                        )
                                    )
                            Nothing -> fetchFromPeers exe keys peer actor presence root disk session evidenceId wanted dials
    where
        firstBad texts = case filter (isNothing . parseAddress) texts of
            bad : _ -> bad
            [] -> mempty


fetchFromPeers
    :: FilePath
    -> KeyStore
    -> UUID
    -> Actor
    -> Maybe Presence
    -> FilePath
    -> FilePath
    -> OpenBook
    -> E.EvidenceId
    -> Maybe (Id 'KPeer)
    -> [Address]
    -> IO (Either FetchError FetchResult)
fetchFromPeers exe keys peer actor presence root disk session evidenceId wanted dials
    | isNothing (membershipOrganization membership) = pure (Left FetchNoCandidate)
    | not (hasPermissionAt (Id peer) RetrieveEvidence epoch membership) =
        pure (Left FetchNotPermitted)
    | null candidates = pure (Left FetchNoCandidate)
    | Just target <- wanted
    , target `notElem` candidates =
        pure (Left (FetchPeerUnavailable target))
    | otherwise = do
        events <- newChan
        authenticated <- newIORef Set.empty
        stopped <- newEmptyMVar
        discovery <- discoveryValue keys root peer actor
        base <- bookSyncHandler keys root peer actor
        let
            handler =
                base {
                    syncEvidenceChunk = writeChan events . PieceArrived
                    , syncEvidenceFailed = \from evidence reason ->
                        writeChan events (PieceRefused from evidence reason)
                    , syncAuthenticated = \peer' -> Nothing <$ writeChan events (AuthenticatedPeer peer')
                    }
            config =
                EngineConfig {
                    engineExecutable = exe
                    , enginePeer = peer
                    , engineListen = listenAddress
                    , engineDial = dials
                    , engineAuthenticator = membershipAuthenticator keys root peer
                    , engineDiscovery = maybe NoDiscovery BrowseOnly discovery
                    , engineSync = handler
                    }
            engineEvents =
                EngineEvents
                    (const (pure ()))
                    (void . tryPutMVar stopped)
        outcome <-
            withEngine config engineEvents \engine ->
                tryCandidates
                    engine
                    events
                    authenticated
                    keys
                    session
                    evidenceId
                    (maybe candidates (\target -> [target]) wanted)
                    emptyEvidenceAssembly
                    Nothing
        case outcome of
            Left err -> pure (Left err)
            Right (from, assembly) -> recordFetched keys peer actor presence root disk evidenceId from assembly
    where
        membership = bookMembership (openedState session)
        epoch = membershipEpoch membership
        candidates =
            [ memberPeer member
            | member <- findAllMembers membership
            , isNothing (memberRevokedAt member)
            , memberPeer member /= Id peer
            ]
        -- 空きポートで待ち受ける（同期のプロセスとぶつからない。接続は --dial と発見で始める）。
        -- 指定された相手と同じ種類のアドレスで待ち受け、指定がなければ IPv4
        listenAddress = case dials of
            dial : _ -> unspecifiedFor dial
            [] -> anyIpv4


recordFetched
    :: KeyStore
    -> UUID
    -> Actor
    -> Maybe Presence
    -> FilePath
    -> FilePath
    -> E.EvidenceId
    -> UUID
    -> EvidenceAssembly
    -> IO (Either FetchError FetchResult)
recordFetched keys peer actor presence root disk evidenceId from assembly =
    -- 同期で帳簿が進んでいることがあるので、記録の前に開き直す
    openBook keys peer actor root >>= \case
        Left err -> pure (Left (FetchStore err))
        Right session -> do
            let
                bytes = assemblyBytes assembly
                custodian = subjectNameIn (bookActors (openedState session)) actor
            recorded <-
                recordFetchedOriginalFile session {openedPresence = presence} disk evidenceId custodian bytes
            pure case recorded of
                Right _ -> Right (FetchResult evidenceId (Just from) (BS.length bytes) False)
                Left OutputMismatch -> Left FetchHashMismatch
                Left err -> Left (FetchOriginal err)
