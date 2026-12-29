-- | 端末に置くサインインのセッション（設計書 6.25.3）。
module Infrastructure.OpenBook.Actor.Session
    ( sessionFile
    , loadLocalSession
    , saveLocalSession
    , clearLocalSession
    , currentClaim
    , newSessionId
    )
where

import Control.Exception (IOException, try)
import Control.Monad (when)
import Data.Aeson (object, (.:), (.=))
import Data.ByteString (ByteString)
import Data.Time.Clock (getCurrentTime)
import System.Directory (createDirectoryIfMissing, doesFileExist, removeFile)
import System.FilePath ((</>))

import Data.Aeson qualified as Aeson
import Data.Aeson.Types qualified as AesonTypes
import Data.ByteString qualified as BS

import Domain.Actor (ActorId, LocalSession (..), SessionId, chooseClaim)
import Domain.Actor.Approval (ActorClaim (..))
import Domain.Book (bookActors, bookMembership)
import Domain.Membership (membershipEpoch)
import Domain.Shared.Actor (Actor (..))
import Domain.Shared.Id (Id (..))
import Infrastructure.Codec (Stored (..), parseStored)
import Infrastructure.IdGen (generateId)
import Infrastructure.OpenBook.Session
import Infrastructure.Store.Layout (stateDir, writeDurably)
import Infrastructure.Store.Tx (StoredBook (storedState))


-- セッション（6.25.3） -------------------------------------------------------

sessionFile :: FilePath -> FilePath
sessionFile root = stateDir root </> "session.json"


loadLocalSession :: FilePath -> IO (Maybe LocalSession)
loadLocalSession root = do
    bytes <- try (BS.readFile (sessionFile root)) :: IO (Either IOException ByteString)
    pure $ case bytes of
        Left _ -> Nothing
        Right raw -> Aeson.decodeStrict raw >>= parseSession
    where
        parseSession = AesonTypes.parseMaybe $ Aeson.withObject "session" \o -> do
            actor <- o .: "actor" >>= stored
            session <- o .: "session" >>= stored
            expires <- o .: "expiresAt"
            pure (LocalSession actor session expires)
        stored value = either fail pure (parseStored value)


-- | 端末に今あるセッションを置き換える（サインアウトせずにもう一度サインインできる）。
saveLocalSession :: FilePath -> LocalSession -> IO ()
saveLocalSession root session = do
    createDirectoryIfMissing True (stateDir root)
    writeDurably
        root
        True
        (sessionFile root)
        ( Aeson.encode
            ( object
                [ "actor" .= toStored (localSessionActor session)
                , "session" .= toStored (localSessionId session)
                , "expiresAt" .= localSessionExpiresAt session
                ]
            )
        )


clearLocalSession :: FilePath -> IO ()
clearLocalSession root = do
    exists <- doesFileExist (sessionFile root)
    when exists (removeFile (sessionFile root))


-- | 現在の主体と、有効ならこの端末のサインイン（'chooseClaim'）。登録簿にいる利用者でなければ、帳簿を開いた主体のまま。
currentClaim
    :: OpenBook
    -> Maybe ActorId
    -- ^ 明示的に選んだ利用者（@--actor@）
    -> Maybe ActorId
    -- ^ 既定の利用者（端末の設定）
    -> IO (Actor, Maybe LocalSession)
currentClaim session chosen usual = do
    now <- getCurrentTime
    local <- loadLocalSession (openedRoot session)
    let
        claimIn registry = chooseClaim now epoch (Id (openedPeer session)) registry local chosen usual
    pure case bookActors state >>= claimIn of
        Just claim@(SignedIn _ _) -> (User claim, local)
        Just claim -> (User claim, Nothing)
        Nothing -> (openedActor session, Nothing)
    where
        -- 利用者とセッションは端末のもの。仮想帳簿を使っていても、正本の今の登録で決める（6.24.8）
        state = case openedSource session of
            Canonical -> openedState session
            InSandbox _ ->
                maybe
                    (storedState (openedStored session))
                    (\(_, _, canonical) -> canonical)
                    (openedCanonicalView session)
        epoch = membershipEpoch (bookMembership state)


-- | 新しいセッションの識別子。
newSessionId :: IO SessionId
newSessionId = generateId
