{- | 仮想帳簿の保存（設計書 6.24.8・9.1、eyrie 要件 5.10）。

仮想帳簿は、正本とは別の eyrie の記録とする。記録の名前は仮想帳簿の識別子そのもので、
置き場は端末ローカル領域の @.owl/sandbox/<仮想帳簿の ID>/record/@。正本の記録・同期・
バックアップには入れない（MG16）。名前が違うので、仮想帳簿の記録のファイルを正本の
記録に写しても、正本の記録としては開かない。

根の記録には、この端末の登録と、仮想帳簿の名前・起点・作成時刻を書く。続く記録には
Tx のヘッダとイベントを、抹消できる値としてではなく一つの文字列として書く。仮想帳簿に
値の抹消はなく、破棄は記録ごと消す。文字列の中身も記録の鍵で暗号化される。

使っている仮想帳簿の ID だけを @.owl/sandbox/current@ に平文で置く。
-}
module Infrastructure.Lineage.Sandbox
    ( StoredSandbox (..)
    , loadSandboxIds
    , loadSandbox
    , appendSandbox
    , appendSandboxTx
    , discardSandbox
    , loadSelection
    , saveSelection
    , clearSelection
    )
where

import Control.Monad (unless, when)
import Control.Monad.Except (ExceptT (..), liftEither, runExceptT, throwError, withExceptT)
import Control.Monad.IO.Class (liftIO)
import Data.Aeson (Value, eitherDecodeStrict, object, withObject, (.:), (.=))
import Data.Aeson.Types (parseEither)
import Data.Bifunctor (first)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict (Map)
import Data.Maybe (isNothing, mapMaybe)
import Data.Text (Text)
import Data.Time.Clock (UTCTime)
import Data.UUID.Types (UUID)
import Eyrie hiding (Judged, Refusal, Rule (..), Standpoint (..), StoreFailed, Unreadable, current)
import GHC.Generics (Generic)
import System.Directory
    ( createDirectoryIfMissing
    , doesDirectoryExist
    , doesFileExist
    , listDirectory
    , removeDirectoryRecursive
    , removeFile
    )
import System.FilePath ((</>))

import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.List.NonEmpty qualified as NE
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.UUID.Types qualified as UUID
import Eyrie qualified
import Eyrie.Access qualified as Access
import Eyrie.Definition qualified as Definition
import Steady.Utf8 qualified as Utf8

import Domain.Authority
    ( Change (..)
    , Permission (Write)
    , Proof (..)
    , Recipient (..)
    , Subject (Device)
    , permissionsOf
    )
import Domain.Authority.Carried (Carried (..))
import Domain.Authority.Key (VerifyingKey, mkRecordKeyName, recordKeyNameBytes)
import Domain.Book (BookId, TxHeader (..))
import Domain.Event (DomainEvent)
import Domain.Management.Tags (SandboxId)
import Domain.Sandbox
import Domain.Shared.Digest (TxDigest, sha256)
import Domain.Shared.Id (Id (..), Kind (KTx))
import Infrastructure.Codec (Stored (..), canonicalJson, parseStored)
import Infrastructure.Codec.Document (fromStoredDocument, isCurrent, storedDocument, typedAs)
import Infrastructure.Crypto.KeyStore (KeyStore)
import Infrastructure.Lineage.KeyRing
    ( Desk (..)
    , custodyOf
    , deviceSigner
    , deviceVerifier
    , newRecordKeyFor
    )
import Infrastructure.Lineage.Signing (checkedAgainst)
import Infrastructure.Lineage.Spoken (Grant (..), Who, principalOf)
import Infrastructure.Store.Layout
    ( StoreError (..)
    , StoreReason (..)
    , detailReason
    , guarded
    , renameDirectoryDurably
    , sandboxesDir
    , withLock
    , writeDurably
    )
import Infrastructure.Store.Layout.Path (tmpDir)

import Domain.Actor.Registry qualified as Registry
import Domain.Membership qualified as Device


-- | 読み込んだ仮想帳簿と、その Tx の 'TxDigest'。
data StoredSandbox = StoredSandbox {
    storedSandbox :: SandboxBook
    , storedSandboxDigests :: Map (Id 'KTx) TxDigest
    }
    deriving stock (Eq, Show)


-- | 仮想帳簿の記録に並べて書くもの。端末の登録、名前と起点、Tx の順にだけ現れる。
data SandboxEvent
    = Carrying (Carried Who)
    | Described SandboxId Text (Id 'KTx) UTCTime
    | -- | Tx のヘッダとイベント。抹消できる値としてではなく、一つの文字列として書く
      Recorded Text
    deriving stock (Eq, Generic, Show)


instance Stored SandboxEvent


-- | 記録を断った理由。値そのものは入れない。
data SandboxViolation
    = NotDescribed
    | AlreadyDescribed
    | AnotherSandbox
    | AnotherBook
    | UnreadableTx
    | Refused SandboxError
    deriving stock (Eq, Show)


folderOf :: FilePath -> SandboxId -> FilePath
folderOf root (Id i) = sandboxesDir root </> UUID.toString i


recordOf :: FilePath -> SandboxId -> FilePath
recordOf root i = folderOf root i </> "record"


selectionFile :: FilePath -> FilePath
selectionFile root = sandboxesDir root </> "current"


-- | 記録の名前は、仮想帳簿の識別子そのもの。正本の記録とは名前が違う。
sandboxRecordName :: SandboxId -> Maybe RecordName
sandboxRecordName (Id i) = recordName (LBS.toStrict (UUID.toByteString i))


deskOf :: KeyStore -> UUID -> BookId -> Desk
deskOf keys peer book = Desk book (Id peer) keys


{- | 仮想帳簿の記録として扱うための組み合わせ。

書けるのは、根で登録したこの端末だけである。ほかの主体の登録・失効・鍵の受け渡しは、
根の端末登録と記録の鍵の受け渡しを除いて受け付けない。Tx は 'recordInSandbox' の規則で
つながり、正本でだけ受け付ける記録は断る。
-}
sandboxApplication
    :: BookId
    -> SandboxId
    -> Registry.OrganizationId
    -> Application Grant SandboxEvent (Maybe SandboxBook) SandboxViolation
sandboxApplication book i org =
    Definition.application
        ( Rules {
            powers =
                Powers {
                    mayControl = \_ _ -> \case
                        Enrol _ -> True
                        Entrust _ _ -> True
                        _ -> False
                    , mayResolve = \_ _ -> False
                    , endorsing = \_ _ -> NoWord
                    , isWeighty = const False
                    }
            , chosen = Map.empty
            , rule = Eyrie.Rule Nothing stepped
            }
        )
        Definition.Definition {
            Definition.decodeEvent = either (const Nothing) Just . fromSandboxEvent
            , Definition.controlOf = \case
                Carrying carried -> controlIn' carried
                _ -> Nothing
            , Definition.reliesOn = \entry -> Map.singleton (spokenBy entry) (Set.singleton (May Write))
            , Definition.erases = const Set.empty
            , Definition.checkSignature = \case
                Carrying carried -> checkedAgainst org carried
                _ -> \_ _ -> Forged
            }
    where
        controlIn' carried = case carried of
            Carried (HandingKey name to) _ ->
                (`Entrust` Set.map recipient to) <$> keyName (recordKeyNameBytes name)
            _ -> controlInCarried carried
        recipient = \case
            Already who -> Enrolled (principalOf who)
            EnrolledAlong at -> EnrolledHere at
        stepped _ entry state = case (state, spoken entry) of
            (Nothing, [Carrying _, Carrying _, Described itself name base createdAt])
                | itself /= i -> Left AnotherSandbox
                | otherwise -> first Refused (Just <$> createSandbox i name base createdAt)
            (Nothing, _) -> Left NotDescribed
            (Just _, Described {} : _) -> Left AlreadyDescribed
            (Just sandbox, [Recorded text]) -> do
                (header, events) <- maybe (Left UnreadableTx) Right (decodeTx text)
                unless (txBook header == book) (Left AnotherBook)
                first Refused (Just <$> recordInSandbox header events sandbox)
            (Just _, _) -> Left UnreadableTx


-- | 登録の操作を eyrie の形にする。鍵の受け渡しは 'sandboxApplication' で分ける。
controlInCarried :: Carried Who -> Maybe (Control Grant)
controlInCarried carried = case change carried of
    Enrolling permissions before proof ->
        Just
            ( Enrol
                ( Enrolment
                    (Set.mapMonotonic May permissions <> foldMap (Set.singleton . VerifiedBy) (verifiedBy carried))
                    (principalOf <$> before)
                    (proving proof)
                )
            )
    EnrollingSuccessor permissions ->
        Just
            ( EnrolForOneUse
                (Set.mapMonotonic May permissions <> foldMap (Set.singleton . VerifiedBy) (verifiedBy carried))
            )
    Revoking who -> Just (Revoke (principalOf who))
    Withdrawing who permissions -> Just (Withdraw (principalOf who) (Set.mapMonotonic May permissions))
    HandingKey _ _ -> Nothing
    where
        proving = \case
            Keyless -> NoProof
            SignsWhenUsed -> ItsSignature
            SignsFromEnrolment -> ItsSignatureThroughout


toSandboxEvent :: SandboxEvent -> Either String (Typed Plain)
toSandboxEvent event = storedDocument event >>= typedAs "Sandbox"


fromSandboxEvent :: Typed ValueRef -> Either String SandboxEvent
fromSandboxEvent typed@(Typed name _ contents)
    | name /= "Sandbox" = Left "仮想帳簿の記録でない"
    | not (isCurrent typed) = Left "知らない版"
    | otherwise = fromStoredDocument contents


encodeTx :: TxHeader -> [DomainEvent] -> Text
encodeTx header events =
    Utf8.decodeUtf8
        ( LBS.toStrict
            ( canonicalJson
                (object ["header" .= toStored header, "events" .= toStored events])
            )
        )


decodeTx :: Text -> Maybe (TxHeader, [DomainEvent])
decodeTx text = do
    value <-
        either (const Nothing) Just (eitherDecodeStrict (TE.encodeUtf8 text) :: Either String Value)
    either (const Nothing) Just . parseEither (withObject "sandbox Tx" pair) $ value
    where
        pair o = do
            header <- o .: "header" >>= either fail pure . parseStored
            events <- o .: "events" >>= either fail pure . parseStored
            pure (header, events)


-- | この端末にある仮想帳簿の ID。
loadSandboxIds :: FilePath -> IO (Either StoreError [SandboxId])
loadSandboxIds root = guarded do
    exists <- doesDirectoryExist (sandboxesDir root)
    names <- if exists then listDirectory (sandboxesDir root) else pure []
    pure (Right (sortIds (map Id (mapMaybe UUID.fromString names))))
    where
        sortIds = Map.keys . Map.fromList . map (\i -> (i, ()))


{- | 仮想帳簿を読み込む。記録が開けて、起点が正本にあり、先端が一つに合うものだけを受け付ける。
@digestOf@ は正本の Tx の 'TxDigest'。起点が正本にない（別の時点のバックアップから復元したなど）なら、
何を起点に試算したのか示せないので断る。
-}
loadSandbox
    :: KeyStore
    -> FilePath
    -> UUID
    -> BookId
    -> Registry.OrganizationId
    -> (Id 'KTx -> Maybe TxDigest)
    -> SandboxId
    -> IO (Either StoreError StoredSandbox)
loadSandbox keys root peer book org digestOf i = guarded $ runExceptT do
    present <- liftIO (doesDirectoryExist (recordOf root i))
    unless present (throwError (SandboxMissing i))
    (sandbox, digests) <- ExceptT (withRecord' keys root peer book org i readSandboxRecord)
    when
        (isNothing (digestOf (sandboxBase sandbox)))
        (throwError (Unreadable (folderOf root i) "the base Tx is not in the book"))
    pure (StoredSandbox sandbox digests)


readSandboxRecord
    :: forall s
     . Record s Grant SandboxEvent (Maybe SandboxBook) SandboxViolation
    -> IO (Either StoreError (SandboxBook, Map (Id 'KTx) TxDigest))
readSandboxRecord r = runExceptT do
    sandbox <- ExceptT (agreedSandbox r)
    digests <- ExceptT (txDigests r)
    pure (sandbox, digests)


agreedSandbox
    :: Record s Grant SandboxEvent (Maybe SandboxBook) SandboxViolation
    -> IO (Either StoreError SandboxBook)
agreedSandbox r
    | not (null (troubles r)) || not (Map.null (waiting r)) || Set.size (position r) /= 1 =
        pure (Left (Unreadable "" "the sandbox history is incomplete"))
    | otherwise = pure case reading (calculated r) of
        Agreed _ (Just sandbox) -> Right sandbox
        _ -> Left (Unreadable "" "the sandbox record does not agree")


txDigests
    :: Record s Grant SandboxEvent (Maybe SandboxBook) SandboxViolation
    -> IO (Either StoreError (Map (Id 'KTx) TxDigest))
txDigests r =
    first (const (Unreadable "" "the sandbox record cannot be read"))
        <$> foldCommits r (wholeRange r) gather Map.empty
    where
        gather digests judged = case judgedEntry judged of
            Just entry
                | [Recorded text] <- spoken entry
                , Just (header, _) <- decodeTx text ->
                    Map.insert (txId header) (sha256 (commitIdBytes (identity (judgedFootprint judged)))) digests
            _ -> digests


withRecord'
    :: KeyStore
    -> FilePath
    -> UUID
    -> BookId
    -> Registry.OrganizationId
    -> SandboxId
    -> ( forall s
          . Record s Grant SandboxEvent (Maybe SandboxBook) SandboxViolation -> IO (Either StoreError a)
       )
    -> IO (Either StoreError a)
withRecord' keys root peer book org i act = do
    result <-
        withRecord
            Whole
            ( bindRecord
                (sandboxApplication book i org)
                (custodyOf (deskOf keys peer book))
                (localStore (recordOf root i))
            )
            (\done -> completed done \_ record -> act record)
    pure
        (either (const (Left (Unreadable (folderOf root i) "the sandbox record cannot be opened"))) id result)


{- | 新しい仮想帳簿を置く（Tx はまだない）。根の記録に、この端末の登録と名前・起点を書く。
記録の鍵は置き場に入れてから渡す。書けずに終わっても、使わない鍵が置き場に残るだけである。
-}
appendSandbox
    :: KeyStore
    -> FilePath
    -> UUID
    -> BookId
    -> Registry.OrganizationId
    -> SandboxBook
    -> IO (Either StoreError ())
appendSandbox keys root peer book org sandbox = guarded $ withLock root peer $ runExceptT do
    let
        i = sandboxId sandbox
        desk = deskOf keys peer book
    present <- liftIO (doesDirectoryExist (folderOf root i))
    when present (throwError (StoreFailed (ExternalReason "仮想帳簿がすでにあります")))
    signer <- signerOf desk
    verifier <- verifierOf desk
    recordName' <- maybe (throwError (StoreFailed InvalidKeyMaterial)) pure (sandboxRecordName i)
    key <- withExceptT (StoreFailed . detailReason . show) (ExceptT (newRecordKeyFor recordName' desk))
    name <-
        maybe (throwError (StoreFailed InvalidKeyMaterial)) pure (mkRecordKeyName (keyNameBytes key))
    let
        carried =
            [ Carried
                (Enrolling (permissionsOf (Device (Id peer) Device.Owner)) Nothing SignsWhenUsed)
                (Just verifier)
            , Carried (HandingKey name (Set.singleton (EnrolledAlong 0))) Nothing
            ]
        said' =
            NE.fromList
                ( map Carrying carried
                    <> [ Described
                            i
                            (sandboxName sandbox)
                            (sandboxBase sandbox)
                            (sandboxCreatedAt sandbox)
                       ]
                )
    draft <- liftEither (first (StoreFailed . detailReason) (draftOf' said'))
    liftIO (createDirectoryIfMissing True (folderOf root i))
    held <-
        liftIO
            ( withNewRecord
                (bindRecord (sandboxApplication book i org) (custodyOf desk) (localStore (recordOf root i)))
                recordName'
                (Founder 0 signer)
                draft
                (pure . const ())
            )
    liftEither (first (const (StoreFailed (ExternalReason "仮想帳簿を作れません"))) held)


draftOf' :: NonEmpty SandboxEvent -> Either String Draft
draftOf' said' = (\typed -> Definition.draft typed Null) <$> traverse toSandboxEvent said'


signerOf :: Desk -> ExceptT StoreError IO Signer
signerOf desk =
    withExceptT (StoreFailed . detailReason . show) (ExceptT (deviceSigner desk))
        >>= maybe (throwError (KeyAbsent "")) pure


verifierOf :: Desk -> ExceptT StoreError IO VerifyingKey
verifierOf desk =
    withExceptT (StoreFailed . detailReason . show) (ExceptT (deviceVerifier desk))
        >>= maybe (throwError (KeyAbsent "")) pure


{- | 仮想帳簿に Tx を一つ追記し、その 'TxDigest' を返す。@sandbox@ は判断に使った（追記する前の）仮想帳簿。
ほかのプロセスが先に追記していれば 'Stale'、破棄されていれば 'SandboxMissing' とする。
-}
appendSandboxTx
    :: KeyStore
    -> FilePath
    -> UUID
    -> BookId
    -> Registry.OrganizationId
    -> SandboxBook
    -> TxHeader
    -> [DomainEvent]
    -> IO (Either StoreError TxDigest)
appendSandboxTx keys root peer book org sandbox header events = guarded $ withLock root peer $ runExceptT do
    let
        i = sandboxId sandbox
        desk = deskOf keys peer book
    present <- liftIO (doesDirectoryExist (recordOf root i))
    unless present (throwError (SandboxMissing i))
    signer <- signerOf desk
    draft <-
        liftEither (first (StoreFailed . detailReason) (draftOf' (Recorded (encodeTx header events) :| [])))
    ExceptT (withRecord' keys root peer book org i (appendToSandboxRecord root sandbox signer draft))


appendToSandboxRecord
    :: FilePath
    -> SandboxBook
    -> Signer
    -> Draft
    -> forall s
     . Record s Grant SandboxEvent (Maybe SandboxBook) SandboxViolation
    -> IO (Either StoreError TxDigest)
appendToSandboxRecord root sandbox signer draft r = do
    current <- agreedSandbox r
    case current of
        Left failure -> pure (Left failure)
        Right held
            | sandboxHead held /= sandboxHead sandbox ->
                pure (Left (Stale [sandboxHead sandbox] [sandboxHead held]))
            | otherwise -> case (Set.toList (position r), authorOf r) of
                ([ref], Just author) -> do
                    done <- append r ref author signer draft
                    pure case done of
                        Right written -> completed written \_ next -> case Set.toList (position next) of
                            [ref'] -> Right (sha256 (commitIdBytes (refersTo ref')))
                            _ -> Left (Unreadable (folderOf root (sandboxId sandbox)) "the sandbox record does not agree")
                        Left HeadsMoved -> Left (Stale [sandboxHead sandbox] [])
                        Left NotAHead -> Left (Stale [sandboxHead sandbox] [])
                        Left _ -> Left (StoreFailed (ExternalReason "仮想帳簿に記録できません"))
                _ -> pure (Left (Unreadable (folderOf root (sandboxId sandbox)) "the sandbox record does not agree"))


-- | 根で登録した端末。登録は一つだけである。
authorOf
    :: Record s Grant SandboxEvent (Maybe SandboxBook) SandboxViolation
    -> Maybe Principal
authorOf r = case Set.toList (position r) of
    [ref] -> do
        authority <- Access.authorityAt r ref
        case Map.keys (everyEnrolment authority) of
            [author] -> Just author
            _ -> Nothing
    _ -> Nothing


{- | 仮想帳簿を破棄する。使っているものなら、先に正本へ戻す。フォルダの名前を変えてから消すので、途中で止まっても
仮想帳簿としては残らない（@.owl/tmp/@ に残ったものは、中断した書込の一時ファイルと同じに知らせる）。
-}
discardSandbox :: FilePath -> UUID -> SandboxId -> IO (Either StoreError ())
discardSandbox root peer i = guarded $ withLock root peer $ runExceptT do
    present <- liftIO (doesDirectoryExist (folderOf root i))
    unless present (throwError (SandboxMissing i))
    selected <- ExceptT (loadSelection root)
    when (selected == Just i) (ExceptT (clearSelection root))
    liftIO do
        createDirectoryIfMissing True (tmpDir root)
        renameDirectoryDurably (folderOf root i) leaving
        removeDirectoryRecursive leaving
    where
        leaving = tmpDir root </> ("sandbox-" <> UUID.toString (uuidOf i))


uuidOf :: Id k -> UUID
uuidOf (Id u) = u


-- | 使っている仮想帳簿。なければ正本を使っている。読めなければ、正本とみなさずに断る。
loadSelection :: FilePath -> IO (Either StoreError (Maybe SandboxId))
loadSelection root = guarded do
    chosen <- doesFileExist (selectionFile root)
    if not chosen
        then pure (Right Nothing)
        else do
            bytes <- BS.readFile (selectionFile root)
            pure
                ( maybe
                    (Left (Unreadable (selectionFile root) "not a sandbox ID"))
                    (Right . Just . Id)
                    (either (const Nothing) (UUID.fromText . T.strip) (Utf8.decodeUtf8' bytes))
                )


saveSelection :: FilePath -> SandboxId -> IO (Either StoreError ())
saveSelection root (Id i) =
    guarded
        (Right <$> writeDurably root True (selectionFile root) (LBS.fromStrict (UUID.toASCIIBytes i)))


-- | 正本に戻す。
clearSelection :: FilePath -> IO (Either StoreError ())
clearSelection root = guarded do
    chosen <- doesFileExist (selectionFile root)
    when chosen (removeFile (selectionFile root))
    pure (Right ())
