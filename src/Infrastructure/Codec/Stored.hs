{-# LANGUAGE DefaultSignatures #-}

-- | 保存する値の表現。型の形から決まる規則と、保存できる型の一覧（9.7）。
module Infrastructure.Codec.Stored
    ( Stored (..)
    , parseStored
    , settled
    , settledList
    , eventVersion
    , version
    , exactFields
    , exactRecord
    , unsupported
    , isUnsupported
    , updateHint
    , Shape (..)
    , shapeName
    , At (..)
    , GStored (..)
    , isWrapper
    , Fields (..)
    , GSum (..)
    , GFields (..)
    , distinct
    )
where

import Control.Monad (unless, when)
import Data.Aeson (Value (..), object, (.:), (.=))
import Data.Aeson.Types (JSONPathElement (Key), Parser, parseEither, (<?>))
import Data.ByteArray.Encoding (Base (Base16), convertFromBase, convertToBase)
import Data.ByteString (ByteString)
import Data.Foldable (toList)
import Data.Kind (Type)
import Data.List (find, isInfixOf)
import Data.List.NonEmpty (NonEmpty, nonEmpty)
import Data.Map.Strict (Map)
import Data.Ratio (denominator, numerator, (%))
import Data.Set (Set)
import Data.Text (Text)
import Data.Time.Calendar (Day)
import Data.Time.Clock (UTCTime (..))
import Data.UUID.Types (UUID)
import Data.Word (Word32, Word64)
import Eyrie (CommitId, DigestName (..), commitId, commitIdBytes, digestName)
import GHC.Generics

import Data.Aeson qualified as Aeson
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Text.Read qualified as T
import Data.UUID.Types qualified as UUID
import Steady.Utf8 qualified as Utf8

import Domain.Actor.Approval (ActorClaim (..))
import Domain.Event (DomainEvent)
import Domain.Shared.Change (ChangeCategory)
import Domain.Shared.DateRange (DateRange, mkDateRange, rangeEnd, rangeStart)
import Domain.Shared.Digest (Digest, KnownPurpose, digestAlgorithm, digestHex, parseDigest)
import Domain.Shared.Epoch (Epoch (..))
import Domain.Shared.Id (Id (..), PolicyId, mkPolicyId)
import Domain.Shared.Money (Money, Positive, mkPositive, toMoney)
import Domain.Shared.Reason (Reason, mkReason, reasonToText)

import Domain.Actor.Registry qualified as ActorRegistry
import Domain.AgentActor qualified as AgentActor
import Domain.Assessment qualified as Assessment
import Domain.Asset qualified as Asset
import Domain.Authority qualified as Authority
import Domain.Authority.Carried qualified as Authority
import Domain.Authority.Key qualified as Authority
import Domain.Book.Account qualified as Account
import Domain.Book.Settings qualified as Settings
import Domain.Book.Step.Standpoint qualified as Standpoint
import Domain.Book.Transaction qualified as Transaction
import Domain.Clearing.Clearing qualified as Clearing
import Domain.Closing qualified as Closing
import Domain.Contract qualified as Contract
import Domain.Contract.Apportionment qualified as Apportionment
import Domain.Contract.CounterpartySchedule qualified as CounterpartySchedule
import Domain.Contract.Purpose qualified as Settlement
import Domain.Contract.Schedule qualified as Schedule
import Domain.Contract.Settlement qualified as Settlement
import Domain.Deadline qualified as Deadline
import Domain.Deadline.Types qualified as DeadlineTypes
import Domain.Decision qualified as Decision
import Domain.EntityLifecycle qualified as Lifecycle
import Domain.Evidence qualified as Evidence
import Domain.Fact qualified as Fact
import Domain.Ingestion qualified as Ingestion
import Domain.Label qualified as Label
import Domain.Ledger.JournalEntry qualified as Journal
import Domain.LegalRule qualified as LegalRule
import Domain.Management qualified as Management
import Domain.Management.Tags qualified as Tags
import Domain.Master.Counterparty qualified as Counterparty
import Domain.Master.JournalTemplate qualified as JournalTemplate
import Domain.Master.Office qualified as Office
import Domain.Membership qualified as Membership
import Domain.OriginalErasure qualified as OriginalErasure
import Domain.Period.FiscalYear qualified as Period
import Domain.Policy qualified as Policy
import Domain.Preservation qualified as Preservation
import Domain.ProductionProject qualified as ProductionProject
import Domain.Reconciliation qualified as Reconciliation
import Domain.Redaction qualified as Redaction
import Domain.Reporting qualified as Reporting
import Domain.Royalty qualified as Royalty
import Domain.Shared.Actor qualified as Actor
import Domain.Shared.Check qualified as Check
import Domain.Shared.Id qualified as Id
import Domain.Shared.Money qualified as Money
import Domain.Shared.Ref qualified as Ref
import Domain.Storage qualified as Storage
import Domain.Tax qualified as Tax
import Domain.Tax.Registration qualified as Registration
import Domain.TaxReturn qualified as TaxReturn
import Domain.Taxpayer qualified as Taxpayer


-- | 保存できる値。既定の実装は Generic による（上の「構成子の形」）。
class Stored a where
    toStored :: a -> Value
    default toStored :: (GStored (Rep a), Generic a) => a -> Value
    toStored = gToStored . from
    fromStored :: Value -> Parser a
    default fromStored :: (GStored (Rep a), Generic a) => Value -> Parser a
    fromStored = fmap to . gFromStored


parseStored :: Stored a => Value -> Either String a
parseStored = parseEither (settled . fromStored)


{- | 読んだ値をその場で計算し終える。

復号した値の部品は、どれもこれを通して組み立てる。先送りにすると、残った計算が復号の途中の JSON を丸ごとつかみ、
帳簿を開いている間のメモリが、値そのものの何倍にもなる（12.4）。部品がそれぞれ計算し終えているので、
外側の構成子まで計算すれば、値の全体が計算し終わる。
-}
settled :: Parser a -> Parser a
settled parser = parser >>= (pure $!)


-- | 要素を順に読み、並びの最後まで計算し終える（'traverse' は並びの後ろを先送りにする）。
settledList :: (a -> Parser b) -> [a] -> Parser [b]
settledList parse items = do
    parsed <- traverse parse items
    settled (pure (foldr (\x rest -> x `seq` rest `seq` (x : rest)) [] parsed))


-- | イベントの形式の版。
eventVersion :: Int
eventVersion = 3


-- | 版の確認：新しすぎれば OWL の更新を案内し、それ以外の違う版は拒否する（DR-043）。
version :: String -> Int -> Int -> Parser ()
version what supported v = do
    when (v > supported) (unsupported (what <> " " <> show v <> " はこの OWL より新しい"))
    unless (v == supported) (fail ("未知の" <> what <> " " <> show v))


-- | オブジェクトの欄が @names@ とちょうど一致すること（DR-043。知らない欄を黙って読み飛ばさない）。
exactFields :: String -> [Key.Key] -> KeyMap.KeyMap Value -> Parser ()
exactFields what names o =
    unless (KeyMap.size o == length names && all (`KeyMap.member` o) names) $
        case (filter (`notElem` names) (KeyMap.keys o), filter (not . (`KeyMap.member` o)) names) of
            ([], missing) -> fail (what <> " の欄が足りない：" <> show missing)
            (extra, _) -> unsupported (what <> " に知らない欄がある：" <> show extra)


-- | 欄がちょうど @names@ のオブジェクトを読む。
exactRecord :: String -> [Key.Key] -> (KeyMap.KeyMap Value -> Parser a) -> Value -> Parser a
exactRecord what names parse = Aeson.withObject what \o -> exactFields what names o *> parse o


{- | この OWL が知らない版・種類・欄による失敗。壊れたデータと区別し、更新を案内する（DR-043）。
受け取ったオブジェクトを Quarantine に置くときの理由（「未対応の版」、9.11.6）は 'isUnsupported' で見分ける。
-}
unsupported :: String -> Parser a
unsupported what = fail (what <> "。" <> updateHint)


isUnsupported :: String -> Bool
isUnsupported reason = updateHint `isInfixOf` reason


updateHint :: String
updateHint = "OWL を更新すること"


-- * Generic による既定の形


-- | 構成子の名前・引数の数・レコードかどうか（復号の形を静的に決める）。
data Shape = Shape Text Int Bool


shapeName :: Shape -> Text
shapeName (Shape name _ _) = name


-- | 'datatypeName'・'conName'・'selName' に渡す、値を持たない証人。
data At (m :: Meta) (f :: Type -> Type) a = At


class GStored f where
    gToStored :: f p -> Value
    gFromStored :: Value -> Parser (f p)


instance (Datatype d, GSum f) => GStored (D1 d f) where
    gToStored (M1 x) = case (wrapper, gEncode x) of
        (True, (_, [(_, v)])) -> v
        (_, (name, [])) -> String name
        (_, (name, fields))
            | all (not . null . fst) fields ->
                Object (KeyMap.fromList (("tag", String name) : [(Key.fromString k, v) | (k, v) <- fields]))
            | otherwise -> object ["tag" .= name, "contents" .= contents (map snd fields)]
        where
            wrapper = isWrapper (datatypeName (At :: At d f ())) (gShapes (At :: At d f ()))
            contents = \case
                [v] -> v
                vs -> Aeson.toJSON vs
    gFromStored v
        | isWrapper typeName shapes =
            M1 <$> decodeWith shapes (Fields KeyMap.empty [v]) (shapeName <$> single shapes)
        | otherwise =
            M1 <$> case v of
                String name -> decodeWith shapes (Fields KeyMap.empty []) (Just name)
                Object o -> case KeyMap.lookup "tag" o of
                    Just (String name) -> do
                        case find ((== name) . shapeName) shapes of
                            Just (Shape _ arity record)
                                | record -> pure ()
                                | KeyMap.size o /= (if arity > 0 then 2 else 0) -> fail ("欄が形式と違う：" <> T.unpack name)
                            _ -> pure ()
                        positional <- case (find ((== name) . shapeName) shapes, KeyMap.lookup "contents" o) of
                            (Just (Shape _ 1 False), Just c) -> pure [c]
                            (Just (Shape _ n False), Just (Array cs)) | n > 1 -> pure (toList cs)
                            (Just (Shape _ n False), _) | n > 0 -> fail ("contents が不正：" <> T.unpack name)
                            _ -> pure []
                        decodeWith shapes (Fields o positional) (Just name)
                    _ -> fail ("tag がない：" <> typeName)
                _ -> fail ("構成子を表す文字列またはオブジェクトでない：" <> typeName)
        where
            typeName = datatypeName (At :: At d f ())
            shapes = gShapes (At :: At d f ())
            single = \case
                [s] -> Just s
                _ -> Nothing
            decodeWith known fields = \case
                Just name
                    | Just parser <- gDecode name fields -> parser
                    | otherwise -> unsupported ("未知の構成子 " <> T.unpack name <> "（" <> typeName <> "）")
                Nothing -> fail ("構成子がない：" <> typeName <> show (map shapeName known))


-- | 型名と同じ名前の構成子が、名前のない値を一つだけ包む。
isWrapper :: String -> [Shape] -> Bool
isWrapper typeName = \case
    [Shape name 1 False] -> T.unpack name == typeName
    _ -> False


data Fields = Fields (KeyMap.KeyMap Value) [Value]


class GSum f where
    gShapes :: At d f () -> [Shape]
    gEncode :: f p -> (Text, [(String, Value)])
    gDecode :: Text -> Fields -> Maybe (Parser (f p))


instance (GSum f, GSum g) => GSum (f :+: g) where
    gShapes _ = gShapes (At :: At d f ()) <> gShapes (At :: At d g ())
    gEncode = \case
        L1 x -> gEncode x
        R1 x -> gEncode x
    gDecode name fields = (fmap L1 <$> gDecode name fields) `orElse` (fmap R1 <$> gDecode name fields)
        where
            orElse (Just a) _ = Just a
            orElse Nothing b = b


instance (Constructor c, GFields f) => GSum (C1 c f) where
    gShapes _ = [Shape name (gArity (At :: At c f ())) (conIsRecord (At :: At c f ()))]
        where
            name = T.pack (conName (At :: At c f ()))
    gEncode (M1 x) = (T.pack (conName (At :: At c f ())), gFieldsTo x)
    gDecode name (Fields o positional)
        | name == T.pack (conName (At :: At c f ())) = Just do
            -- 欄の不足は 'gFieldsFrom' が拒否するので、数が合えば知らない欄もない
            when
                ( conIsRecord (At :: At c f ())
                    && KeyMap.size o > gArity (At :: At c f ()) + 1
                )
                (unsupported (T.unpack name <> " に知らない欄がある"))
            (x, rest) <- gFieldsFrom o positional
            unless (null rest) (fail ("引数が多すぎる：" <> T.unpack name))
            pure (M1 x)
        | otherwise = Nothing


class GFields f where
    gArity :: At m f () -> Int
    gFieldsTo :: f p -> [(String, Value)]
    gFieldsFrom :: KeyMap.KeyMap Value -> [Value] -> Parser (f p, [Value])


instance GFields U1 where
    gArity _ = 0
    gFieldsTo _ = []
    gFieldsFrom _ vs = pure (U1, vs)


instance (GFields f, GFields g) => GFields (f :*: g) where
    gArity _ = gArity (At :: At m f ()) + gArity (At :: At m g ())
    gFieldsTo (x :*: y) = gFieldsTo x <> gFieldsTo y
    gFieldsFrom o vs = do
        (x, rest) <- gFieldsFrom o vs
        (y, rest') <- gFieldsFrom o rest
        pure (x :*: y, rest')


instance (Selector s, Stored a) => GFields (S1 s (K1 i a)) where
    gArity _ = 1
    gFieldsTo (M1 (K1 x)) = [(selName (At :: At s (K1 i a) ()), toStored x)]
    gFieldsFrom o vs = case selName (At :: At s (K1 i a) ()) of
        "" -> case vs of
            v : rest -> do
                x <- settled (fromStored v)
                pure (M1 (K1 x), rest)
            [] -> fail "引数が足りない"
        name -> do
            x <-
                maybe (fail ("欄がない：" <> name)) (settled . fromStored) (KeyMap.lookup (Key.fromString name) o)
                    <?> Key (Key.fromString name)
            pure (M1 (K1 x), vs)


-- * 基本の型


instance Stored Text where
    toStored = Aeson.toJSON
    fromStored = Aeson.parseJSON


instance Stored Int where
    toStored = Aeson.toJSON
    fromStored = Aeson.parseJSON


{- | 桁数に上限のない整数（金額・丸める前の値・版）は、10 進の文字列にする。JSON の数は、2 の 53 乗を超えると、
読む実装によって値が変わる（設計書 9.2.3）。
-}
instance Stored Integer where
    toStored = String . T.show
    fromStored = Aeson.withText "整数" \text -> case T.signed T.decimal text of
        Right (n, "") | T.show n == text -> pure n
        _ -> fail "整数の 10 進表記が不正"


instance Stored Bool where
    toStored = Aeson.toJSON
    fromStored = Aeson.parseJSON


instance Stored Day where
    toStored = Aeson.toJSON
    fromStored = Aeson.parseJSON


instance Stored UTCTime where
    toStored = Aeson.toJSON
    fromStored v = do
        -- 'UTCTime' の欄は正格でないので、日と時刻をそれぞれ計算し終える
        UTCTime day time <- Aeson.parseJSON v
        UTCTime <$> settled (pure day) <*> settled (pure time)


instance Stored UUID where
    toStored = String . UUID.toText
    fromStored = Aeson.withText "UUID" \t -> maybe (fail ("UUID でない：" <> T.unpack t)) pure (UUID.fromText t)


instance Stored Rational where
    toStored r = object ["numerator" .= toStored (numerator r), "denominator" .= toStored (denominator r)]
    fromStored = exactRecord "Rational" ["numerator", "denominator"] \o -> do
        d <- o .: "denominator" >>= fromStored
        when (d <= 0) (fail "分母は正")
        (% d) <$> (o .: "numerator" >>= fromStored)


instance Stored a => Stored (Maybe a) where
    toStored = maybe Null toStored
    fromStored = \case
        Null -> pure Nothing
        v -> Just <$> settled (fromStored v)


instance Stored a => Stored [a] where
    toStored = Aeson.toJSON . map toStored
    fromStored = Aeson.withArray "list" (settledList (settled . fromStored) . toList)


instance Stored a => Stored (NonEmpty a) where
    toStored = toStored . toList
    fromStored v = fromStored v >>= maybe (fail "空でない配列") pure . nonEmpty


instance (Stored a, Stored b) => Stored (a, b) where
    toStored (a, b) = Aeson.toJSON [toStored a, toStored b]
    fromStored = Aeson.withArray "pair" \vs -> case toList vs of
        [a, b] -> (,) <$> settled (fromStored a) <*> settled (fromStored b)
        _ -> fail "要素が 2 つの配列"


instance (Ord k, Stored k, Stored v) => Stored (Map k v) where
    toStored = toStored . Map.toAscList
    fromStored v = do
        pairs <- fromStored v
        distinct (length pairs) Map.size (Map.fromList pairs)


instance (Ord a, Stored a) => Stored (Set a) where
    toStored = toStored . Set.toAscList
    fromStored v = do
        elements <- fromStored v
        distinct (length elements) Set.size (Set.fromList elements)


-- | 同じキー・要素が二度現れる列は読まない（どちらを採るかを黙って選ばない）。
distinct :: Int -> (c -> Int) -> c -> Parser c
distinct listed size collected
    | size collected == listed = pure collected
    | otherwise = fail "同じキーが二度ある"


-- * 検証付きの値オブジェクト


instance Stored (Id k) where
    toStored (Id u) = toStored u
    fromStored v = Id <$> fromStored v


instance Stored Positive where
    toStored = toStored . toMoney
    fromStored v = fromStored v >>= either (fail . ("正の金額でない：" <>) . show) pure . mkPositive


instance Stored Reason where
    toStored = toStored . reasonToText
    fromStored v = fromStored v >>= either (fail . ("理由が不正：" <>) . show) pure . mkReason


-- | @{"alg": アルゴリズム ID, "value": 16 進}@。読めない ID・用途の違う ID は拒否する（DR-052, CR5）。
instance KnownPurpose p => Stored (Digest p) where
    toStored d = object ["alg" .= digestAlgorithm d, "value" .= digestHex d]
    fromStored = exactRecord "digest" ["alg", "value"] \o -> do
        algorithm <- o .: "alg"
        hex <- o .: "value"
        maybe (fail ("読めないハッシュ：" <> T.unpack algorithm)) pure (parseDigest algorithm hex)


instance Stored PolicyId where
    toStored = gToStored . from
    fromStored v = fromStored v >>= maybe (fail "方針 ID でない") pure . mkPolicyId


instance Stored DateRange where
    toStored r = toStored (rangeStart r, rangeEnd r)
    fromStored v = fromStored v >>= maybe (fail "期間の開始が終了より後") pure . uncurry mkDateRange


instance Stored Char where
    toStored c = String (T.singleton c)
    fromStored = Aeson.withText "Char" \t -> case T.unpack t of
        [c] -> pure c
        _ -> fail "1 文字の文字列"


instance (Stored a, Stored b) => Stored (Either a b)


-- 規則の識別子と版は、読むときにも作るときと同じ検査を通す
instance Stored LegalRule.RuleId where
    toStored = toStored . LegalRule.ruleIdText
    fromStored v = fromStored v >>= maybe (fail "規則の識別子でない") pure . LegalRule.mkRuleId


instance Stored LegalRule.RuleVersion where
    toStored = toStored . LegalRule.ruleVersionNumber
    fromStored v = fromStored v >>= maybe (fail "規則の版でない") pure . LegalRule.mkRuleVersion


-- 課税期間の識別子と保存先の識別情報は、読むときにも作るときと同じ検査を通す（識別情報に認証情報を通さない。ST1）
instance Stored Taxpayer.TaxPeriodId where
    toStored = toStored . Taxpayer.taxPeriodText
    fromStored v = fromStored v >>= maybe (fail "課税期間の識別子でない") pure . Taxpayer.mkTaxPeriodId


instance Stored Storage.StorageIdentity where
    toStored = toStored . Storage.storageIdentityText
    fromStored v = fromStored v >>= maybe (fail "保存先の識別情報でない") pure . Storage.mkStorageIdentity


instance Stored LegalRule.RuleSetVersion where
    toStored = gToStored . from
    fromStored v = fromStored v >>= maybe (fail "規則の組の版でない") pure . LegalRule.mkRuleSetVersion


-- * 帳簿の型（Generic による既定の形）


instance Stored Account.Account


instance Stored Account.AccountEvent


instance Stored Account.Subaccount


instance Stored Account.SubaccountRequirement


instance Stored Account.AccountStatus


instance Stored Account.AccountType


instance Stored Account.Side


instance Stored ActorClaim


{- | 主体。名乗り（'Declared'）は @{"tag":"User","contents":名前}@ で保存し、
それ以外の段は @contents@ に主張のオブジェクトを持つ。
-}
instance Stored Actor.Actor where
    toStored = \case
        Actor.User (Declared name) ->
            object ["tag" .= ("User" :: Text), "contents" .= name]
        Actor.User claim ->
            object ["tag" .= ("User" :: Text), "contents" .= toStored claim]
        Actor.System name ->
            object ["tag" .= ("System" :: Text), "contents" .= name]
        Actor.Rule name ruleVersion ->
            object ["tag" .= ("Rule" :: Text), "contents" .= [toStored name, toStored ruleVersion]]
    fromStored = exactRecord "Actor" ["tag", "contents"] \o -> do
        tag <- o .: "tag" :: Parser Text
        contents <- o .: "contents"
        case tag of
            "User" -> case contents of
                String name -> pure (Actor.User (Declared name))
                _ -> Actor.User <$> fromStored contents
            "System" -> Actor.System <$> fromStored contents
            "Rule" -> case contents of
                Array parts
                    | [name, ruleVersion] <- toList parts ->
                        Actor.Rule <$> fromStored name <*> fromStored ruleVersion
                _ -> fail "Rule の主体が不正"
            _ -> fail "未知の主体"


instance Stored Asset.AssetAccounts


instance Stored Assessment.AssessmentEvent


instance Stored Assessment.Assessment


instance Stored Assessment.AssessmentContent


instance Stored Assessment.AssessmentStatus


instance Stored Assessment.ReportStage


instance Stored Assessment.AffectedPeriod


instance Stored Assessment.Materiality


instance Stored Assessment.Answer


instance Stored Assessment.ErrorConclusion


instance Stored Assessment.Measure


instance Stored Assessment.QualitativeFactor


instance Stored Assessment.FactorKind


instance Stored Asset.AssetEvent


instance Stored Asset.AssetValuation


instance Stored Asset.Disposal


instance Stored Asset.EconomicResource


instance Stored Asset.EstimateInput


instance Stored Asset.EstimateVersion


instance Stored Asset.ResourceInput


instance Stored Check.CheckResult


instance Stored Check.CheckStatus


instance Stored Check.Finding


instance Stored Clearing.Allocation


instance Stored Clearing.Clearing


instance Stored Clearing.ClearingEvent


instance Stored Clearing.ClearingStatus


instance Stored Closing.Ack


instance Stored Closing.CloseStatus


instance Stored Closing.CloseTarget


instance Stored Closing.ClosingEvent


instance Stored Closing.PeriodClose


instance Stored Decision.AccountingDecision


instance Stored Decision.Amends


instance Stored Decision.Calculation


instance Stored Decision.DecisionEvent


instance Stored Decision.DecisionInput


instance Stored Decision.PeriodEffect


instance Stored Decision.DecisionKind


instance Stored Decision.DecisionStatus


instance Stored Decision.EstimateBasis


instance Stored Decision.Outcome


-- | バイト列は16進文字列で保存する（公開鍵・署名）。
instance Stored ByteString where
    toStored = String . Utf8.decodeUtf8 . convertToBase Base16
    fromStored = Aeson.withText "ByteString" \t ->
        either fail pure (convertFromBase Base16 (TE.encodeUtf8 t))


instance Stored Epoch where
    toStored (Epoch n) = Aeson.toJSON n
    fromStored v = do
        n <- Aeson.parseJSON v
        if n >= 1 then pure (Epoch n) else fail "Membership Epoch が不正"


instance Stored Word32 where
    toStored = Aeson.toJSON
    fromStored = Aeson.parseJSON


instance Stored Word64 where
    toStored = Aeson.toJSON
    fromStored = Aeson.parseJSON


instance Stored Membership.MemberRole


instance Stored Membership.Permission


instance Stored Membership.MemberSigningKey where
    toStored = toStored . Membership.memberSigningKeyBytes
    fromStored v =
        fromStored v
            >>= maybe (fail "端末の署名公開鍵が不正") pure . Membership.mkMemberSigningKey


instance Stored Membership.MemberExchangeKey where
    toStored = toStored . Membership.memberExchangeKeyBytes
    fromStored v =
        fromStored v
            >>= maybe (fail "端末の鍵交換公開鍵が不正") pure . Membership.mkMemberExchangeKey


instance Stored Membership.OrganizationRootKey where
    toStored = toStored . Membership.organizationRootKeyBytes
    fromStored v =
        fromStored v
            >>= maybe (fail "Organization Root 公開鍵が不正") pure . Membership.mkOrganizationRootKey


instance Stored Membership.MembershipEvent


-- * 権限の操作（"Domain.Authority"）


instance Stored CommitId where
    toStored i = object ["method" .= method, "value" .= toStored (commitIdBytes i)]
        where
            DigestName method = digestName i
    fromStored = exactRecord "CommitId" ["method", "value"] \o -> do
        method <- o .: "method"
        value <- o .: "value" >>= fromStored
        maybe (fail "記録の識別子が不正") pure (commitId (DigestName method) value)


instance Stored c => Stored (Standpoint.Enrolled c)


instance Stored Authority.Permission


instance Stored Authority.Proof


instance (Ord p, Stored p) => Stored (Authority.Recipient p)


instance (Ord p, Stored p) => Stored (Authority.Change p)


instance (Ord p, Stored p) => Stored (Authority.Carried p)


instance Stored Authority.VerifyingKey


instance Stored Authority.RecordKeyName where
    toStored = toStored . Authority.recordKeyNameBytes
    fromStored v = fromStored v >>= maybe (fail "記録の鍵の名前が不正") pure . Authority.mkRecordKeyName


instance Stored ActorRegistry.CredentialId where
    toStored = toStored . ActorRegistry.credentialIdBytes
    fromStored v =
        fromStored v
            >>= maybe (fail "credential ID が不正") pure . ActorRegistry.mkCredentialId


instance Stored ActorRegistry.PasskeyPublicKey where
    toStored = toStored . ActorRegistry.passkeyPublicKeyBytes
    fromStored v =
        fromStored v
            >>= maybe (fail "パスキーの公開鍵が不正") pure . ActorRegistry.mkPasskeyPublicKey


instance Stored ActorRegistry.InvitationKey where
    toStored = toStored . ActorRegistry.invitationKeyBytes
    fromStored v =
        fromStored v
            >>= maybe (fail "招待の公開鍵が不正") pure . ActorRegistry.mkInvitationKey


instance Stored ActorRegistry.JoiningSignature where
    toStored = toStored . ActorRegistry.joiningSignatureBytes
    fromStored v =
        fromStored v
            >>= maybe (fail "参加の署名が不正") pure . ActorRegistry.mkJoiningSignature


instance Stored ActorRegistry.ActorRole


instance Stored ActorRegistry.ApprovalPolicy


instance Stored ActorRegistry.NewCredential


instance Stored ActorRegistry.Revocation


instance Stored ActorRegistry.PasskeyEvidence


instance Stored ActorRegistry.SessionTerms


instance Stored ActorRegistry.SessionStart


instance Stored ActorRegistry.ActorEvent


instance Stored DomainEvent


instance Stored Transaction.TxLink


instance Stored Transaction.TxHeader


instance Stored Evidence.Evidence


instance Stored Evidence.EvidenceEvent


instance Stored Evidence.EvidenceInput


instance Stored Evidence.DocumentKind


instance Stored Evidence.AcquisitionMethod


instance Stored Evidence.ScanColor


instance Stored Evidence.SearchItem


instance Stored Evidence.ScanInfo


instance Stored Evidence.Acquisition


instance Stored Evidence.OriginalArtifact


instance Stored Evidence.DocumentFields


instance Stored Evidence.EvidenceLink


instance Stored Evidence.EvidenceStatus


instance Stored Evidence.EvidenceWaiver


instance Stored Evidence.LinkStatus


instance Stored Evidence.WaiverKind


instance Stored Evidence.WaiverStatus


instance Stored LegalRule.Applicability


instance Stored LegalRule.Condition


instance Stored LegalRule.EffectivePeriod


instance Stored LegalRule.EvaluatorVersion


instance Stored LegalRule.LegalRule


instance Stored LegalRule.LegalRuleEvent


instance Stored LegalRule.LegalRuleRef


instance Stored LegalRule.ReviewStatus


instance Stored LegalRule.RuleException


-- | 作るときと同じ検査（出典・値の範囲・版の重複）を、読むときにも通す。
instance Stored LegalRule.RuleSet where
    toStored = gToStored . from
    fromStored v = do
        set <- to <$> gFromStored v
        setVersion <- settled (pure (LegalRule.ruleSetVersion set))
        rules <- settled (pure (LegalRule.ruleSetRules set))
        either (fail . ("規則の組が不正：" <>) . show) pure (LegalRule.mkRuleSet setVersion rules)


instance Stored LegalRule.RuleValue


instance Stored LegalRule.Source


instance Stored LegalRule.TaxpayerType


instance Stored LegalRule.DeadlineValue


instance Stored Fact.BusinessEvent


instance Stored Fact.FactContent


instance Stored Fact.FactDates


instance Stored Fact.FactEvent


instance Stored Fact.FactKind


instance Stored Fact.FactLink


instance Stored Fact.FactLinkStatus


instance Stored Fact.FactOrigin


instance Stored Fact.FactRelationKind


instance Stored Fact.FactStatus


instance Stored Fact.KnownOn


instance Stored Fact.RevisionKind


instance Stored Fact.Revision


instance Stored Id.PolicyRef


instance Stored ChangeCategory


instance Stored Ingestion.AmountColumns


instance Stored Ingestion.AmountFormat


instance Stored Ingestion.Column


instance Stored Ingestion.Coverage


instance Stored Ingestion.DateFormat


instance Stored Ingestion.DuplicateBasis


instance Stored Ingestion.Encoding


instance Stored Ingestion.ImportBatch


instance Stored Ingestion.ImportResult


instance Stored Ingestion.IngestionEvent


instance Stored Ingestion.NegativeFormat


instance Stored Ingestion.NormalizedRow


instance Stored Ingestion.Observation


instance Stored Ingestion.ProfileInput


instance Stored Ingestion.ProfileRef


instance Stored Ingestion.Resolution


instance Stored Ingestion.RowError


instance Stored Ingestion.RowIssue


instance Stored Journal.EntryKind


instance Stored Journal.EntryStatus


instance Stored Journal.JournalEntry


instance Stored Journal.JournalEvent


instance Stored Journal.JournalLine


instance Stored Journal.LineId


instance Stored Journal.LineInput


instance Stored Journal.Origin


instance Stored Journal.PostingKey


instance Stored Money where
    toStored (Money.Money currency minor) =
        object
            ["tag" .= String "Money", "currency" .= toStored currency, "minor" .= toStored minor]
    fromStored = exactRecord "Money" ["tag", "currency", "minor"] \o -> do
        tag <- o .: "tag"
        unless (tag == ("Money" :: Text)) (fail "Money のタグが不正")
        Money.Money <$> (o .: "currency" >>= fromStored) <*> (o .: "minor" >>= fromStored)


instance Stored Money.Currency


instance Stored Money.RoundingMethod


instance Stored Money.RoundingResult


instance Stored Period.FiscalYear


instance Stored Period.FiscalYearId


instance Stored Period.Period


instance Stored Period.PeriodEvent


instance Stored Period.PeriodId


instance Stored Policy.DepreciationDefaults


instance Stored Policy.DepreciationMethod


instance Stored Policy.DepreciationStart


instance Stored Policy.EvidenceRule


instance Stored Policy.MeasurementBasis


instance Stored Policy.PolicyTransition


instance Stored Policy.PolicyContent


instance Stored Policy.PolicyEvent


instance Stored Policy.PolicyVersion


instance Stored Policy.StandardRef


instance Stored Policy.Treatment


instance Stored Policy.RuleCondition


instance Stored Policy.RuleLineTemplate


instance Stored Policy.RuleOutcome


instance Stored Policy.DecisionRule


instance Stored Reconciliation.DifferenceKind


instance Stored Reconciliation.Justification


instance Stored Reconciliation.ManualBalance


instance Stored Reconciliation.Pair


instance Stored Reconciliation.PairBasis


instance Stored Reconciliation.RecResult


instance Stored Reconciliation.Reconciliation


instance Stored Reconciliation.ReconciliationEvent


instance Stored Reconciliation.ReconciliationStatus


instance Stored Ref.EntityRef


instance Stored Reporting.Figure


instance Stored Reporting.FinalizedReport


instance Stored Reporting.ReportBasis


instance Stored Reporting.IssueChannel


instance Stored Reporting.Issuance


instance Stored Reporting.ReportEdition


instance Stored Reporting.ReportLineage


instance Stored Reporting.ReportEvent


instance Stored Reporting.ReportKind


instance Stored Reporting.ReportRange


instance Stored Reporting.ReportSpec


instance Stored Reporting.ReportStatus


instance Stored Reporting.ReportSeal


instance Stored Reporting.Statement


instance Stored Settings.Book


instance Stored Settings.BookEvent


instance Stored Settings.BookInput


instance Stored Settings.BookSetting


instance Stored Settings.Entity


instance Stored Settings.EntityKind


instance Stored Office.OfficeAddress


instance Stored Office.OfficeInput


instance Stored Office.OfficeEvent


instance Stored Counterparty.InvoiceRegistrationNumber where
    toStored = toStored . Counterparty.registrationNumberText
    fromStored v =
        fromStored v
            >>= maybe (fail "適格請求書発行事業者の登録番号の形式でない") pure . Counterparty.mkInvoiceRegistrationNumber


instance Stored Counterparty.CounterpartyRole


instance Stored Counterparty.CounterpartyInput


instance Stored Counterparty.CounterpartyEvent


instance Stored JournalTemplate.TemplateLine


instance Stored JournalTemplate.JournalTemplateInput


instance Stored JournalTemplate.JournalTemplateEvent


instance Stored Tags.Axis


instance Stored Tags.AxisRequirement


instance Stored Tags.TaxTreatment


instance Stored Tags.RateBasis


instance Stored Tags.AppliedRate


instance Stored Tags.PartyRegistration


instance Stored Tags.LineTax


instance Stored Tags.LineTags


instance Stored Tags.Occurrence


instance Stored Journal.ReversalPlan


instance Stored Management.DimensionStatus


instance Stored Management.DimensionValue


instance Stored Management.DepartmentInput


instance Stored Management.HierarchyVersion


instance Stored Management.DayOfMonth


instance Stored Management.Schedule


instance Stored Management.RecurringInput


instance Stored Management.TagReassignment


instance Stored Tags.PeriodKey where
    toStored = gToStored . from
    fromStored v = do
        key <- to <$> gFromStored v
        maybe (fail "年月でない") pure (Tags.mkPeriodKey (Tags.periodKeyYear key) (Tags.periodKeyMonth key))


instance Stored Management.BudgetCellKey


instance Stored Management.BudgetEdition


instance Stored Management.BasisKind


instance Stored Management.AllocationPresentation


instance Stored Management.AllocationVersion


instance Stored Management.ManagementEvent


instance Stored Contract.ContractKind


instance Stored Contract.BillingCycle


instance Stored Contract.PaymentTerms


instance Stored Contract.RenewalTerms


instance Stored Contract.ContractInput


instance Stored Schedule.FinancingSide


instance Stored Schedule.FinancingTerms


instance Stored Schedule.OpeningPrincipal


instance Stored Schedule.RepaymentMethod


instance Stored Schedule.DueDateRule


instance Stored Schedule.DueDay


instance Stored Schedule.HolidayRule


instance Stored Schedule.InterestConvention


instance Stored Schedule.DayCount


instance Stored Schedule.DailyBasis


instance Stored Schedule.BoundaryDays


instance Stored Schedule.MovedDates


instance Stored Schedule.InterestTiming


instance Stored Schedule.Amendment


instance Stored Schedule.TermsChange


instance Stored Schedule.Prepayment


instance Stored Schedule.PrepaymentEffect


instance Stored Schedule.PrepaymentInterest


instance Stored Schedule.LineKey


instance Stored Schedule.ScheduleItem


instance Stored Settlement.SettlementPurpose


instance Stored Settlement.AllocationBasis


instance Stored Settlement.SettlementPart


instance Stored Settlement.Settlement


instance Stored Apportionment.ApportionmentSide


instance Stored Apportionment.FirstMonth


instance Stored Apportionment.ApportionmentBasis


instance Stored Apportionment.ApportionmentTerms


instance Stored Apportionment.ApportionmentStatus


instance Stored Apportionment.Apportionment


instance Stored CounterpartySchedule.StatedPayment


instance Stored CounterpartySchedule.CounterpartySchedule


instance Stored CounterpartySchedule.RecordedSchedule


instance Stored Contract.ContractEvent


instance Stored AgentActor.AgentPermission


instance Stored AgentActor.AgentInput


instance Stored AgentActor.AgentStateKind


instance Stored AgentActor.AgentActor


instance Stored AgentActor.DraftStatus


instance Stored AgentActor.AgentDraft


instance Stored AgentActor.AgentState


instance Stored AgentActor.AgentEvent


instance Stored TaxReturn.FilingKind


instance Stored TaxReturn.FiledTax


instance Stored TaxReturn.TaxReturnStatus


instance Stored TaxReturn.FilingDifference


instance Stored TaxReturn.TaxReturnInput


instance Stored TaxReturn.TaxReturn


instance Stored TaxReturn.TaxReturnState


instance Stored TaxReturn.TaxReturnEvent


instance Stored ProductionProject.ProjectStateKind


instance Stored ProductionProject.ProductionCost


instance Stored ProductionProject.ProductionProjectInput


instance Stored ProductionProject.ProductionProject


instance Stored ProductionProject.ProductionProjectState


instance Stored ProductionProject.ProductionProjectEvent


instance Stored Royalty.EstimateMethod


instance Stored Royalty.RoyaltyEstimateInput


instance Stored Royalty.RoyaltyReportInput


instance Stored Royalty.RoyaltyEstimate


instance Stored Royalty.RoyaltyReport


instance Stored Royalty.RoyaltyPeriod


instance Stored Royalty.RoyaltyState


instance Stored Royalty.RoyaltyEvent


instance Stored Label.LabelName where
    toStored = toStored . Label.labelNameText
    fromStored v = fromStored v >>= either (fail . ("ラベルの名前が不正：" <>) . show) pure . Label.mkLabelName


instance Stored Label.LabelEvent


instance Stored Label.LabelState


instance Stored Lifecycle.FiscalYearChangeInput


instance Stored Lifecycle.ClosureKind


instance Stored Lifecycle.ClosureInput


instance Stored Lifecycle.GoingConcernConclusion


instance Stored Lifecycle.GoingConcernAssessmentInput


instance Stored Lifecycle.FiscalYearChange


instance Stored Lifecycle.Closure


instance Stored Lifecycle.GoingConcernAssessment


instance Stored Lifecycle.LifecycleState


instance Stored Lifecycle.LifecycleEvent


instance Stored DeadlineTypes.DeadlineCategory


instance Stored DeadlineTypes.DueOffset


instance Stored Deadline.DeadlineKey


instance Stored Deadline.DeadlineCompletion


instance Stored Deadline.DeadlineCompletionState


instance Stored Deadline.DeadlineEvent


-- * 納税者・法定保存・保存先・税務・例外的な削除


instance Stored LegalRule.RuleGap


instance Stored LegalRule.StartRule


instance Stored LegalRule.PeriodBasis


instance Stored Taxpayer.Jurisdiction


instance Stored Taxpayer.TaxpayerInput


instance Stored Taxpayer.Filing


instance Stored Taxpayer.ConsumptionTaxStatus


instance Stored Taxpayer.InvoiceRegistration


instance Stored Taxpayer.PeriodProfile


instance Stored Taxpayer.ConsumptionTaxMethod


instance Stored Taxpayer.Unmet


instance Stored Taxpayer.Unresolved


instance Stored Taxpayer.MethodEligibility


instance Stored Taxpayer.MethodSelection


instance Stored Taxpayer.TaxPeriodMethod


instance Stored Taxpayer.TaxpayerEvent


instance Stored Storage.ProviderType


instance Stored Storage.StorageOperation


instance Stored Storage.RetentionFeatureKind


instance Stored Storage.FeatureCheck


instance Stored Storage.RetentionFeature


instance Stored Storage.StorageInput


instance Stored Storage.SealedLocator


instance Stored Storage.LocationInput


instance Stored Storage.Availability


instance Stored Storage.VerificationKind


instance Stored Storage.FailureReason


instance Stored Storage.VerificationResult


instance Stored Storage.Verification


instance Stored Storage.StorageEvent


instance Stored Preservation.DocumentCategory


instance Stored Preservation.RetentionInput


instance Stored Preservation.RetentionComponent


instance Stored Preservation.RetentionGap


instance Stored Preservation.RetentionResult


instance Stored Preservation.PreservationProfile


instance Stored Preservation.ClassificationBasis


instance Stored Preservation.Classification


instance Stored Preservation.ObligationInput


instance Stored Preservation.RetentionRecord


instance Stored Preservation.ObligationStatus


instance Stored Preservation.PreservationObligation


instance Stored Preservation.TamperMeasure


instance Stored Preservation.MeasureKind


instance Stored Preservation.PreservationRecord


instance Stored Preservation.SearchArrangement


instance Stored Preservation.PracticeDeclaration


instance Stored Preservation.LocationFact


instance Stored Preservation.Requirement


instance Stored Preservation.Problem


instance Stored Preservation.Finding


instance Stored Preservation.ComplianceResult


instance Stored Preservation.ComplianceAssessment


instance Stored Preservation.PreservationEvent


instance Stored Tax.TaxCategory


instance Stored Tax.DeductionEligibility


instance Stored Tax.TaxBasis


instance Stored Tax.TaxAssessmentInput


instance Stored Tax.TaxAssessmentStatus


instance Stored Tax.TaxAssessment


instance Stored Tax.TaxEvent


instance Stored Registration.RegistrationStatus


instance Stored Registration.RegistrationCheck


instance Stored Registration.RegistrationStanding


instance Stored Evidence.TaxRateAmount


instance Stored Redaction.RedactionBasis


instance Stored Redaction.RedactedValue


instance Stored Redaction.RedactionEvent


instance Stored OriginalErasure.OriginalErasureSealBody


instance Stored OriginalErasure.OriginalErasureAttestation


instance Stored OriginalErasure.OriginalErasureSeal


instance Stored OriginalErasure.OriginalLocationAttestation


instance Stored OriginalErasure.OriginalLocationErased


instance Stored OriginalErasure.OriginalErasurePayload
