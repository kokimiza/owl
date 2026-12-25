{-# LANGUAGE DefaultSignatures #-}

{- | Tx の body の JSON 形式（設計書 9.2.3・9.3.1・9.7）。

ドメインの型は Generic だけを導出し、JSON の形はこのモジュールだけが決める（ドメインは aeson に依存しない）。
すべてのインスタンスをクラスと同じモジュールに置くので、orphan instance は生じない。

構成子の形：

* 引数のない構成子は文字列（@"Draft"@）
* レコードは @{"tag": 構成子, フィールド…}@（@Nothing@ のフィールドは null）
* 位置引数は @{"tag": 構成子, "contents": 値}@（引数が 2 つ以上なら配列）
* 型名と同じ名前の構成子が値を一つだけ包む型（@PeriodId@ など）は、包んだ値そのもの

一つの値の表し方は一通りに限る。知らない欄・足りない欄（値がなければ null と書く）のあるオブジェクトは読まない（DR-043）。
欄を足す・消す・名前を変えるときは、イベントの形式の版（'eventVersion'）を上げる。

スマートコンストラクタを持つ値オブジェクトは、復号でも同じ検証を通す（壊れたファイルから不正な値を作らない）。
-}
module Infrastructure.Codec
    ( Stored (..)
    , parseStored
    , TxBody (..)
    , authoredTx
    , encodeTxBody
    , encodeTxBodyWithProofs
    , decodeTxBody
    , approvalDigest
    , proofDigest
    , decodeDevelopmentTx
    , recordMigration
    , version
    , exactFields
    , exactRecord
    , unsupported
    , isUnsupported
    , canonicalJson
    , txFormat
    , eventVersion
    )
where

import Control.Monad (unless)
import Data.Aeson (Value (..), object, (.:), (.=))
import Data.Aeson.RFC8785 (encodeCanonical)
import Data.Aeson.Types (parseEither)
import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty, nonEmpty)
import Data.Map.Strict (Map)
import Data.UUID.Types (UUID)

import Data.Aeson qualified as Aeson
import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteString.Lazy qualified as LBS
import Data.Map.Strict qualified as Map
import Data.Text qualified as T

import Domain.Book (TxHeader (..), TxLink (..))
import Domain.Book.AuthoredTx (AuthoredTx (..))
import Domain.Book.Merge.Identity (mergeRule)
import Domain.Event (DomainEvent)
import Domain.Shared.Digest (Digest, HashPurpose (..), TxDigest, sha256)
import Domain.Shared.Epoch (Epoch (..))
import Domain.Shared.Id (Id (..), Kind (KTx))
import Infrastructure.Codec.Stored

import Domain.Actor.Registry qualified as ActorRegistry


-- * Tx


-- | Tx の body の形式（9.3.1・9.7）。2：Canonical Store（親を Tx ID と 'TxDigest' の組で参照する）。
txFormat :: Int
txFormat = 2


-- | 保存した Tx の body：ヘッダ・作成した端末・親の 'TxDigest'・イベント。
data TxBody = TxBody {
    bodyHeader :: TxHeader
    , bodyPeer :: UUID
    , bodyEpoch :: Epoch
    -- ^ Tx を作った時点の Membership Epoch（6.22.2）。
    , bodyParents :: Map (Id 'KTx) TxDigest
    , bodyEvents :: [DomainEvent]
    , -- 足すパスキーの所有の証明（6.25.2）。無い Tx では空
      bodyCredentialProofs :: [ActorRegistry.PasskeyEvidence]
    , bodyMigratedFrom :: Maybe TxDigest
    }
    deriving stock (Eq, Show)


-- | 記録の権限と失効の境界の判断に渡す形。
authoredTx :: TxBody -> AuthoredTx
authoredTx body =
    AuthoredTx {
        authoredHeader = bodyHeader body
        , authoredParents = Map.keysSet (bodyParents body)
        , authoredBy = Id (bodyPeer body)
        , authoredEpoch = bodyEpoch body
        , authoredEvents = bodyEvents body
        }


-- | Tx の body を作る。親の 'TxDigest' は @digestOf@ で引く。引けない親があれば、その ID を返す（作らない）。
encodeTxBody
    :: (Id 'KTx -> Maybe TxDigest) -> UUID -> Epoch -> TxHeader -> [DomainEvent] -> Either (Id 'KTx) Value
encodeTxBody digestOf peer epoch header events =
    encodeTxBodyWithProofs digestOf peer epoch header events []


{- | 所有の証明（6.25.2）を伴う Tx の body を作る。
証明が空のときは @credentialProofs@ の欄を持たない（空の配列は読まない）。
-}
encodeTxBodyWithProofs
    :: (Id 'KTx -> Maybe TxDigest)
    -> UUID
    -> Epoch
    -> TxHeader
    -> [DomainEvent]
    -> [ActorRegistry.PasskeyEvidence]
    -> Either (Id 'KTx) Value
encodeTxBodyWithProofs digestOf peer (Epoch epoch) header events proofs = do
    link <- linkValue (txLink header)
    pure
        ( object
            ( [ "format" .= txFormat
              , "repository" .= toStored (txBook header)
              , "tx" .= toStored (txId header)
              , "link" .= link
              , "peer" .= toStored peer
              , "epoch" .= epoch
              , "actor" .= toStored (txActor header)
              , "recordedAt" .= toStored (txRecordedAt header)
              , "events" .= map versioned events
              ]
                <> [ "credentialProofs" .= map toStored proofs
                   | not (null proofs)
                   ]
            )
        )
    where
        ref p = maybe (Left p) (\d -> Right (object ["tx" .= toStored p, "digest" .= toStored d])) (digestOf p)
        linkValue = \case
            Genesis -> Right (object ["genesis" .= True])
            Follows p -> (\r -> object ["follows" .= r]) <$> ref p
            Merges parents order ->
                (\rs -> object ["merges" .= rs, "rule" .= mergeRule, "order" .= toStored order])
                    <$> traverse ref (toList parents)
            Resolves parents order excluded reason ->
                ( \rs ->
                    object
                        [ "resolves" .= rs
                        , "order" .= toStored order
                        , "excluded" .= toStored excluded
                        , "reason" .= reason
                        ]
                )
                    <$> traverse ref (toList parents)
        versioned event = case toStored event of
            Object o -> Object (KeyMap.insert "v" (Aeson.toJSON eventVersion) o)
            other -> other


{- | 承認のチャレンジ（6.25.2）：@actor.approval@（証拠）を除き、Actor ID を含む
正規化した Tx 全体の SHA-256。承認を別の Tx に移せない。
-}
approvalDigest :: Value -> Digest 'ApprovalPurpose
approvalDigest body =
    sha256 ("owl/actor-approval/1" <> LBS.toStrict (canonicalJson (withoutApproval body)))


{- | 所有の証明のチャレンジ（6.25.2）：@actor.approval@ と @credentialProofs@ を除いた
正規化した Tx 全体の SHA-256。
-}
proofDigest :: Value -> Digest 'CredentialProofPurpose
proofDigest body =
    sha256 ("owl/credential-proof/1" <> LBS.toStrict (canonicalJson (withoutProofs body)))
    where
        withoutProofs = \case
            Object fields ->
                withoutApproval (Object (KeyMap.delete "credentialProofs" fields))
            other -> withoutApproval other


{- | 主体の承認の証拠だけを取り除く（Actor ID は残す）。

登録・サインイン・承認の主体は、段によらず Actor ID だけにそろえる。
承認の対象は「誰が承認するか」で決まり、段の表し方では変わらない。
-}
withoutApproval :: Value -> Value
withoutApproval = \case
    Object fields ->
        Object
            ( case KeyMap.lookup "actor" fields of
                Just actor -> KeyMap.insert "actor" (stripEvidence actor) fields
                Nothing -> fields
            )
    other -> other
    where
        stripEvidence = \case
            Object actor
                | Just (Object claim) <- KeyMap.lookup "contents" actor
                , Just (String tag) <- KeyMap.lookup "tag" claim
                , tag `elem` ["Registered", "SignedIn", "Approved"]
                , Just contents <- KeyMap.lookup "contents" claim ->
                    Object
                        ( KeyMap.insert
                            "contents"
                            ( case contents of
                                Array parts
                                    | actorId : _ <- toList parts -> actorId
                                other -> other
                            )
                            actor
                        )
            other -> other


-- | 新しすぎる形式・版、未知のイベント、壊れた値は拒否する（OWL の更新またはバックアップからの復元を案内する）。
decodeTxBody :: Value -> Either String TxBody
decodeTxBody = parseEither $ Aeson.withObject "Tx" \o -> do
    version "Tx の形式" txFormat =<< o .: "format"
    exactFields
        "Tx"
        ( ["format", "repository", "tx", "link", "peer", "epoch", "actor", "recordedAt", "events"]
            <> filter (`KeyMap.member` o) ["credentialProofs", "migratedFrom"]
        )
        o
    (link, parents) <- o .: "link" >>= linkOf
    header <-
        TxHeader
            <$> field o "repository"
            <*> field o "tx"
            <*> pure link
            <*> field o "actor"
            <*> field o "recordedAt"
    peer <- field o "peer"
    epoch <- o .: "epoch" >>= epochOf
    events <- o .: "events" >>= traverse eventOf
    proofs <- case KeyMap.lookup "credentialProofs" o of
        Nothing -> pure []
        -- 証明のない Tx は欄を持たない（空の配列と二通りに書けないようにする）
        Just value -> toList <$> fromStored @(NonEmpty ActorRegistry.PasskeyEvidence) value
    origin <- traverse parseOrigin (KeyMap.lookup "migratedFrom" o)
    pure (TxBody header peer epoch (Map.fromList parents) events proofs origin)
    where
        parseOrigin = exactRecord "MigratedFrom" ["format", "digest"] \o -> do
            version "移行元の形式" 1 =<< o .: "format"
            field o "digest"
        field o k = o .: k >>= fromStored
        epochOf n
            | n >= 1 = pure (Epoch n)
            | otherwise = fail "Membership Epoch が不正"
        refOf = exactRecord "parent" ["tx", "digest"] \o -> (,) <$> field o "tx" <*> field o "digest"
        linkOf = Aeson.withObject "link" \o ->
            case ( KeyMap.lookup "genesis" o
                 , KeyMap.lookup "follows" o
                 , KeyMap.lookup "merges" o
                 , KeyMap.lookup "resolves" o
                 ) of
                (Just (Bool True), Nothing, Nothing, Nothing) -> do
                    exactFields "link" ["genesis"] o
                    pure (Genesis, [])
                (Nothing, Just p, Nothing, Nothing) -> do
                    exactFields "link" ["follows"] o
                    (\r -> (Follows (fst r), [r])) <$> refOf p
                (Nothing, Nothing, Just ps, Nothing) -> do
                    exactFields "link" ["merges", "rule", "order"] o
                    rule <- o .: "rule"
                    unless (rule == mergeRule) (unsupported ("未知の統合規則 " <> T.unpack rule))
                    refs <- fromStoredList ps
                    order <- field o "order"
                    parents <- maybe (fail "merges が空") pure (nonEmpty (map fst refs))
                    pure (Merges parents order, refs)
                (Nothing, Nothing, Nothing, Just ps) -> do
                    exactFields "link" ["resolves", "order", "excluded", "reason"] o
                    refs <- fromStoredList ps
                    order <- field o "order"
                    excluded <- field o "excluded"
                    reason <- field o "reason"
                    parents <- maybe (fail "resolves が空") pure (nonEmpty (map fst refs))
                    pure (Resolves parents order excluded reason, refs)
                _ -> fail "link は genesis・follows・merges・resolves のどれか一つ"
        fromStoredList = Aeson.withArray "merges" (traverse refOf . toList)
        eventOf = Aeson.withObject "event" \o -> do
            v <- o .: "v"
            version "イベントの版" eventVersion v
            fromStored (Object (KeyMap.delete "v" o))


-- | 移行専用。開発形式の親参照と数値の金額を読み取る。
decodeDevelopmentTx :: LBS.ByteString -> Either String (TxHeader, [DomainEvent])
decodeDevelopmentTx bytes = Aeson.eitherDecode bytes >>= parseEither (Aeson.withObject "Tx" parse)
    where
        parse o = do
            version "Tx の形式" 1 =<< o .: "format"
            header <-
                TxHeader
                    <$> field o "book"
                    <*> field o "tx"
                    <*> (o .: "link" >>= link)
                    <*> field o "actor"
                    <*> field o "recordedAt"
            events <- o .: "events" >>= traverse event
            pure (header, events)
        field o key = o .: key >>= fromStored
        link = Aeson.withObject "link" \o ->
            case (KeyMap.lookup "genesis" o, KeyMap.lookup "follows" o, KeyMap.lookup "merges" o) of
                (Just (Bool True), Nothing, Nothing) -> pure Genesis
                (Nothing, Just p, Nothing) -> Follows <$> fromStored p
                (Nothing, Nothing, Just ps) -> Merges <$> fromStored ps <*> field o "order"
                _ -> fail "移行元の親参照が不正"
        event = Aeson.withObject "event" \o -> do
            v <- o .: "v"
            version "イベントの版" eventVersion v
            fromStored (convertMoney (Object (KeyMap.delete "v" o)))
        convertMoney = \case
            Object o
                | Just (String "Money") <- KeyMap.lookup "tag" o ->
                    Object (KeyMap.mapWithKey (\key value -> if key == "minor" then convertMinor value else value) o)
            Object o -> Object (fmap convertMoney o)
            Array xs -> Array (fmap convertMoney xs)
            v -> v
        convertMinor v = case Aeson.fromJSON v of
            Aeson.Success (n :: Integer) -> String (T.show n)
            Aeson.Error _ -> v


recordMigration :: Maybe TxDigest -> Value -> Value
recordMigration (Just digest) (Object o) =
    Object
        (KeyMap.insert "migratedFrom" (object ["format" .= (1 :: Int), "digest" .= toStored digest]) o)
recordMigration _ body = body


-- | RFC 8785 に従った正規化 JSON（9.2.3）。
canonicalJson :: Value -> LBS.ByteString
canonicalJson = encodeCanonical
