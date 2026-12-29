-- | Tx の body の JSON 符号化（設計書 9.2.3・9.3.1・9.7）とハッシュの型（9.2.4）。
module Infrastructure.CodecSpec (spec) where

import Data.Aeson (Value (..), decode, eitherDecode, encode, object, toJSON, (.=))
import Data.Either (isLeft)
import Data.Foldable (for_, sequenceA_, toList)
import Data.Int (Int64)
import Data.Kind (Type)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Proxy (Proxy (..))
import Data.Ratio ((%))
import Data.Text (Text)
import Data.Word (Word64)
import GHC.Generics
import Test.Hspec
import Test.QuickCheck (checkCoverage, chooseInteger, cover, forAll, oneof)

import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteString.Lazy qualified as LBS
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE

import Domain.Actor (ActorEvent)
import Domain.AgentActor (AgentEvent)
import Domain.Assessment (AssessmentEvent)
import Domain.Asset (AssetEvent)
import Domain.Book (TxHeader (..), TxLink (..))
import Domain.Book.Account (AccountEvent)
import Domain.Book.Settings (BookEvent)
import Domain.Clearing.Clearing (ClearingEvent)
import Domain.Closing (ClosingEvent)
import Domain.Contract (ContractEvent)
import Domain.Deadline (DeadlineEvent)
import Domain.Decision (DecisionEvent)
import Domain.EntityLifecycle (LifecycleEvent)
import Domain.Event (DomainEvent)
import Domain.Evidence (EvidenceEvent)
import Domain.Fact (FactEvent)
import Domain.Ingestion (IngestionEvent)
import Domain.Label (LabelEvent)
import Domain.Ledger.JournalEntry (JournalEvent)
import Domain.LegalRule (LegalRuleEvent, RuleSet)
import Domain.Management (ManagementEvent)
import Domain.Management.Tags (PeriodKey, mkPeriodKey)
import Domain.Master.Counterparty (CounterpartyEvent)
import Domain.Master.JournalTemplate (JournalTemplateEvent)
import Domain.Master.Office (OfficeEvent)
import Domain.Membership (MembershipEvent)
import Domain.Period.FiscalYear (PeriodEvent)
import Domain.Policy (PolicyEvent)
import Domain.Preservation (PreservationEvent)
import Domain.ProductionProject (ProductionProjectEvent)
import Domain.Reconciliation (ReconciliationEvent)
import Domain.Redaction (RedactionEvent)
import Domain.Reporting (ReportEvent)
import Domain.Royalty (RoyaltyEvent)
import Domain.Shared.DateRange (DateRange)
import Domain.Shared.Digest (ContentHash, TxDigest, digestHex, parseSha256, sha256Text)
import Domain.Shared.Epoch (Epoch (..))
import Domain.Shared.Id (Id (..), Kind (KFact, KTx))
import Domain.Shared.Money (Currency (JPY), Money (..), Positive)
import Domain.Shared.Reason (Reason)
import Domain.Storage (StorageEvent)
import Domain.Tax (TaxEvent)
import Domain.TaxReturn (TaxReturnEvent)
import Domain.Taxpayer (TaxpayerEvent)
import Infrastructure.Codec
import Support.Fixtures (day, expectJust, mkId)
import Support.History
import Support.JsonMutation (fieldMutations)
import Support.Rules (bundledRules)
import Support.Store (testPeer)


-- | 型の構成子名（Generic から求める。往復テストの網羅性の基準）。
class ConNames (f :: Type -> Type) where
    conNames :: Proxy f -> [Text]


instance ConNames f => ConNames (D1 d f) where
    conNames _ = conNames (Proxy :: Proxy f)


instance (ConNames f, ConNames g) => ConNames (f :+: g) where
    conNames _ = conNames (Proxy :: Proxy f) <> conNames (Proxy :: Proxy g)


data At (c :: Meta) (f :: Type -> Type) a = At


instance Constructor c => ConNames (C1 c f) where
    conNames _ = [T.pack (conName (At :: At c f ()))]


namesOf :: forall a. ConNames (Rep a) => Text -> Proxy a -> [(Text, Text)]
namesOf outer _ = [(outer, n) | n <- conNames (Proxy :: Proxy (Rep a))]


allEventTags :: [(Text, Text)]
allEventTags =
    concat
        [ namesOf "AccountEvent" (Proxy :: Proxy AccountEvent)
        , namesOf "PeriodEvent" (Proxy :: Proxy PeriodEvent)
        , namesOf "JournalEvent" (Proxy :: Proxy JournalEvent)
        , namesOf "ClearingEvent" (Proxy :: Proxy ClearingEvent)
        , namesOf "EvidenceEvent" (Proxy :: Proxy EvidenceEvent)
        , namesOf "FactEvent" (Proxy :: Proxy FactEvent)
        , namesOf "PolicyEvent" (Proxy :: Proxy PolicyEvent)
        , namesOf "DecisionEvent" (Proxy :: Proxy DecisionEvent)
        , namesOf "IngestionEvent" (Proxy :: Proxy IngestionEvent)
        , namesOf "LegalRuleEvent" (Proxy :: Proxy LegalRuleEvent)
        , namesOf "ReconciliationEvent" (Proxy :: Proxy ReconciliationEvent)
        , namesOf "AssessmentEvent" (Proxy :: Proxy AssessmentEvent)
        , namesOf "AssetEvent" (Proxy :: Proxy AssetEvent)
        , namesOf "BookEvent" (Proxy :: Proxy BookEvent)
        , namesOf "ClosingEvent" (Proxy :: Proxy ClosingEvent)
        , namesOf "ReportEvent" (Proxy :: Proxy ReportEvent)
        , namesOf "OfficeEvent" (Proxy :: Proxy OfficeEvent)
        , namesOf "CounterpartyEvent" (Proxy :: Proxy CounterpartyEvent)
        , namesOf "JournalTemplateEvent" (Proxy :: Proxy JournalTemplateEvent)
        , namesOf "ContractEvent" (Proxy :: Proxy ContractEvent)
        , namesOf "DeadlineEvent" (Proxy :: Proxy DeadlineEvent)
        , namesOf "LabelEvent" (Proxy :: Proxy LabelEvent)
        , namesOf "TaxpayerEvent" (Proxy :: Proxy TaxpayerEvent)
        , namesOf "PreservationEvent" (Proxy :: Proxy PreservationEvent)
        , namesOf "StorageEvent" (Proxy :: Proxy StorageEvent)
        , namesOf "TaxEvent" (Proxy :: Proxy TaxEvent)
        , namesOf "RedactionEvent" (Proxy :: Proxy RedactionEvent)
        , namesOf "MembershipEvent" (Proxy :: Proxy MembershipEvent)
        , namesOf "ActorEvent" (Proxy :: Proxy ActorEvent)
        , namesOf "ManagementEvent" (Proxy :: Proxy ManagementEvent)
        , namesOf "AgentEvent" (Proxy :: Proxy AgentEvent)
        , namesOf "TaxReturnEvent" (Proxy :: Proxy TaxReturnEvent)
        , namesOf "ProductionProjectEvent" (Proxy :: Proxy ProductionProjectEvent)
        , namesOf "RoyaltyEvent" (Proxy :: Proxy RoyaltyEvent)
        , namesOf "LifecycleEvent" (Proxy :: Proxy LifecycleEvent)
        ]


-- | 符号化したイベントの二段の構成子（文脈とその中のイベント）。
eventTags :: Value -> Maybe (Text, Text)
eventTags = \case
    Object o
        | Just (String outer) <- KeyMap.lookup "tag" o
        , Just inner <- KeyMap.lookup "contents" o ->
            (outer,) <$> tagOf inner
    _ -> Nothing
    where
        tagOf = \case
            String t -> Just t
            Object o | Just (String t) <- KeyMap.lookup "tag" o -> Just t
            _ -> Nothing


encodedEvents :: LBS.ByteString -> [Value]
encodedEvents bytes = case decode bytes of
    Just (Object o) | Just (Array es) <- KeyMap.lookup "events" o -> toList es
    _ -> []


-- | 親の 'TxDigest' は、テストでは親の ID から作る（保存の手順は "Infrastructure.Store.TxSpec" で確かめる）。
parentDigest :: Id 'KTx -> TxDigest
parentDigest (Id u) = sha256Text (T.pack (show u))


encodeTx :: TxHeader -> [DomainEvent] -> LBS.ByteString
encodeTx header events =
    either
        (const "")
        canonicalJson
        (encodeTxBody (Just . parentDigest) testPeer (Epoch 1) header events)


decodeTx :: LBS.ByteString -> Either String (TxHeader, [DomainEvent])
decodeTx bytes = (\b -> (bodyHeader b, bodyEvents b)) <$> (eitherDecode bytes >>= decodeTxBody)


encodedHistory :: History -> [LBS.ByteString]
encodedHistory h = [encodeTx header (toList events) | (header, events) <- historyTxs h]


-- | 符号化した Tx の一部を書き換える（壊れた・新しすぎるファイルの模擬）。
tamper :: (Value -> Value) -> LBS.ByteString -> LBS.ByteString
tamper f bytes = maybe bytes (encode . f) (decode bytes)


atKey :: Text -> (Value -> Value) -> Value -> Value
atKey k f = \case
    Object o -> Object (KeyMap.mapWithKey (\key v -> if key == Key.fromText k then f v else v) o)
    v -> v


firstEvent :: (Value -> Value) -> Value -> Value
firstEvent f = atKey "events" \case
    Array es -> case toList es of
        e : rest -> toJSON (f e : rest)
        [] -> toJSON ([] :: [Value])
    v -> v


ambiguousLink :: Value
ambiguousLink =
    Object
        (KeyMap.fromList [("genesis", Bool True), ("follows", String "0197a000-0000-7000-8000-000000000001")])


rejected :: Either String a -> Bool
rejected = either (const True) (const False)


spec :: Spec
spec = do
    describe "ST1 NFR-REL-001 Tx の符号化と復号の往復" $ do
        it "round-trips every transaction of the rich history" $ do
            h <- richHistory
            sequenceA_
                [ decodeTx (encodeTx header (toList events)) `shouldBe` Right (header, toList events)
                | (header, events) <- historyTxs h
                ]
        it "round-trips every transaction of the closing history" $ do
            h <- closingHistory
            sequenceA_
                [ decodeTx (encodeTx header (toList events)) `shouldBe` Right (header, toList events)
                | (header, events) <- historyTxs h
                ]
        it "round-trips the merge link with its order and a transaction without events" $ do
            h <- closingHistory
            case historyTxs h of
                (g, _) : _ -> do
                    let
                        merge = g {txLink = Merges (mkId 1 :| [mkId 2, mkId 3]) [mkId 3, mkId 2]}
                    decodeTx (encodeTx merge []) `shouldBe` Right (merge, [])
                    -- 親はそれぞれ Tx ID と TxDigest の組で参照する
                    (bodyParents <$> (eitherDecode (encodeTx merge []) >>= decodeTxBody))
                        `shouldBe` Right (Map.fromList [(p, parentDigest p) | p <- [mkId 1, mkId 2, mkId 3]])
                [] -> expectationFailure "empty history"
        it "lists the events of every context of DomainEvent (a new context is not skipped)" $
            Set.fromList (map fst allEventTags)
                `shouldBe` Set.fromList (conNames (Proxy :: Proxy (Rep DomainEvent)))
        it "exercises every event constructor across the two histories (coverage of the round trip)" $ do
            rich <- richHistory
            closing <- closingHistory
            let
                seen =
                    Set.fromList
                        [ t
                        | bytes <- encodedHistory rich <> encodedHistory closing
                        , Just t <- map eventTags (encodedEvents bytes)
                        ]
            -- 利用者のイベントは、承認・証明を伴うため履歴の手順では作らない。
            -- 符号化の往復は Infrastructure.ActorTxSpec で確かめる。
            -- 予算・配賦のイベントは Application の入口がまだないため除く。
            Set.toList
                ( Set.fromList
                    [ tag
                    | tag@(outer, inner) <- allEventTags
                    , outer /= "ActorEvent"
                    , inner `notElem` ["BudgetEditionRecorded", "AllocationVersionAdopted"]
                    ]
                    `Set.difference` seen
                )
                `shouldBe` []
            Set.toList (seen `Set.difference` Set.fromList allEventTags) `shouldBe` []

    describe "P-07 DR-041 DR-051 正規化 JSON の往復と再正規化" $ do
        it "P-07 decoding and re-encoding every transaction of both histories gives the same bytes" $ do
            rich <- richHistory
            closing <- closingHistory
            let
                txs = historyTxs rich <> historyTxs closing
                reencoded bytes = uncurry encodeTx <$> decodeTx bytes
                bytesOf = [encodeTx header (toList events) | (header, events) <- txs]
            length bytesOf `shouldSatisfy` (> 0)
            sequenceA_ [reencoded bytes `shouldBe` Right bytes | bytes <- bytesOf]
            sequenceA_ [canonicalJson <$> decode @Value bytes `shouldBe` Just bytes | bytes <- bytesOf]
        it
            "9.2.3 writes integers without a bound, such as a tax or a value before rounding, as decimal texts"
            $ do
                let
                    huge = 3 * 10 ^ (30 :: Int) + 1 :: Integer
                toStored huge `shouldBe` String (T.show huge)
                toStored (negate huge % 7)
                    `shouldBe` object ["numerator" .= T.show (negate huge), "denominator" .= ("7" :: Text)]
                parseStored (toStored (negate huge % 7)) `shouldBe` Right (negate huge % 7)
        it "9.2.3 reads one spelling of an integer only" $ do
            parseStored (String "-12") `shouldBe` Right (-12 :: Integer)
            for_
                ( map String ["", "-", "012", "+12", "-0", " 12", "12 ", "1e3", "0x1f", "1_000", "(12)", "１２"]
                    <> [toJSON (12 :: Int)]
                )
                \text ->
                    (parseStored text :: Either String Integer) `shouldSatisfy` isLeft
        it "P-07 any amount, including those beyond Int64, round-trips exactly"
            $ checkCoverage
            $ forAll
                (oneof [chooseInteger (-1_000_000, 1_000_000), chooseInteger (-(2 ^ (90 :: Int)), 2 ^ (90 :: Int))])
            $ \n ->
                cover 20 (abs n > toInteger (maxBound :: Int64)) "beyond Int64"
                    $ cover 20 (abs n <= 1_000_000) "small"
                    $ parseStored (toStored (Money JPY n)) == Right (Money JPY n)

    describe "ST2 §6.1 決定的な形式" $ do
        it "writes a versioned header, versioned events and sorted keys without whitespace (canonical JSON)" $ do
            h <- closingHistory
            case encodedHistory h of
                bytes : _ -> do
                    let
                        text = TE.decodeUtf8 (LBS.toStrict bytes)
                        positions =
                            [ T.length (fst (T.breakOn ("\"" <> k <> "\"") text))
                            | k <- ["actor", "events", "format", "link", "peer", "recordedAt", "repository", "tx"]
                            ]
                    positions `shouldBe` Set.toAscList (Set.fromList positions)
                    T.isInfixOf "\n" text `shouldBe` False
                    T.isInfixOf ": " text `shouldBe` False
                    T.isInfixOf "\"format\":2" text `shouldBe` True
                    T.isInfixOf "\"v\":3" text `shouldBe` True
                    T.isInfixOf "\"genesis\":true" text `shouldBe` True
                    canonicalJson <$> decode @Value bytes `shouldBe` Just bytes
                [] -> expectationFailure "empty history"
        it "encodes the same transaction to the same bytes" $ do
            h <- closingHistory
            encodedHistory h `shouldBe` encodedHistory h

    describe "ST3 §6.7 異常系：読込を拒否する" $ do
        let
            withFirstTx check = do
                h <- closingHistory
                case encodedHistory h of
                    _ : bytes : _ -> check bytes
                    _ -> expectationFailure "history too short"
        it "DR-043 rejects a newer transaction format and the development format 1" $
            withFirstTx \bytes -> do
                decodeTx (tamper (atKey "format" (const (Number 3))) bytes) `shouldSatisfy` rejected
                decodeTx (tamper (atKey "format" (const (Number 1))) bytes) `shouldSatisfy` rejected
        it "rejects a newer event version" $
            withFirstTx \bytes ->
                decodeTx (tamper (firstEvent (atKey "v" (const (Number 4)))) bytes) `shouldSatisfy` rejected
        it "rejects a version 1 event" $ do
            h <- closingHistory
            let
                downgrade = \case
                    Object o ->
                        Object
                            ( KeyMap.map
                                downgrade
                                ( KeyMap.delete
                                    "reversalPlan"
                                    ( KeyMap.delete
                                        "axisRequirements"
                                        (KeyMap.delete "liTags" (KeyMap.delete "jlTags" o))
                                    )
                                )
                            )
                    Array xs -> Array (fmap downgrade xs)
                    other -> other
                toVersion1 bytes =
                    tamper
                        ( atKey "events" \case
                            Array es ->
                                toJSON
                                    [ case downgrade event of
                                        Object o -> Object (KeyMap.insert "v" (Number 1) o)
                                        other -> other
                                    | event <- toList es
                                    ]
                            other -> other
                        )
                        bytes
            sequenceA_
                [ decodeTx (toVersion1 (encodeTx header (toList events)))
                    `shouldSatisfy` rejected
                | (header, events) <- historyTxs h
                ]
        it "rejects an unknown event kind" $
            withFirstTx \bytes ->
                decodeTx (tamper (firstEvent (atKey "tag" (const (String "BogusEvent")))) bytes)
                    `shouldSatisfy` rejected
        it "rejects a malformed link, a malformed id and a file that is not JSON" $
            withFirstTx \bytes -> do
                decodeTx (tamper (atKey "link" (const (String "parent"))) bytes) `shouldSatisfy` rejected
                -- 親子関係の種類が一つに決まらない
                decodeTx (tamper (atKey "link" (const ambiguousLink)) bytes) `shouldSatisfy` rejected
                decodeTx (tamper (atKey "tx" (const (String "TX-1234"))) bytes) `shouldSatisfy` rejected
                -- 親を Tx ID だけで参照する（TxDigest がない）旧い形
                decodeTx
                    ( tamper
                        (atKey "link" (const (object ["follows" .= String "0197a000-0000-7000-8000-000000000001"])))
                        bytes
                    )
                    `shouldSatisfy` rejected
                decodeTx (tamper (atKey "peer" (const (String "nobody"))) bytes) `shouldSatisfy` rejected
                decodeTx (LBS.take 40 bytes) `shouldSatisfy` rejected
                decodeTx "" `shouldSatisfy` rejected
        it
            "DR-043 rejects a field it does not know and a missing field, at every depth of every kind of event"
            $ do
                rich <- richHistory
                closing <- closingHistory
                let
                    samples =
                        Map.fromListWith
                            (\_ first -> first)
                            [ (tag, event)
                            | bytes <- encodedHistory rich <> encodedHistory closing
                            , event <- encodedEvents bytes
                            , Just tag <- [eventTags event]
                            ]
                withFirstTx \bytes -> do
                    let
                        withEvent event = tamper (atKey "events" (const (toJSON [event]))) bytes
                        mutations =
                            [ (show tag <> " " <> place, changed)
                            | (tag, event) <- Map.toList samples
                            , (place, changed) <- fieldMutations event
                            ]
                    Map.size samples `shouldSatisfy` (> 100)
                    [tag | (tag, event) <- Map.toList samples, rejected (decodeTx (withEvent event))] `shouldBe` []
                    length mutations `shouldSatisfy` (> 1000)
                    [place | (place, changed) <- mutations, not (rejected (decodeTx (withEvent changed)))]
                        `shouldBe` []
        it "DR-043 rejects an unknown or missing field in the header and the link of a transaction" $
            withFirstTx \bytes -> do
                let
                    outside = maybe [] (fieldMutations . atKey "events" (const (toJSON ([] :: [Value])))) (decode bytes)
                length outside `shouldSatisfy` (> 10)
                [place | (place, changed) <- outside, not (rejected (decodeTx (encode changed)))] `shouldBe` []
        it "accepts the untouched file (the tampering above is what is rejected)" $
            withFirstTx \bytes -> decodeTx (tamper id bytes) `shouldSatisfy` not . rejected

    describe "DR-043 列で表す対応表と集合" $ do
        let
            entry k v = toJSON [String k, String v]
        it "rejects a repeated key instead of keeping the last one" $ do
            parseStored @(Map.Map Text Text) (toJSON [entry "a" "1", entry "b" "2"])
                `shouldBe` Right (Map.fromList [("a", "1"), ("b", "2")])
            parseStored @(Map.Map Text Text) (toJSON [entry "a" "1", entry "a" "2"]) `shouldSatisfy` rejected
            parseStored @(Set.Set Text) (toJSON [String "a", String "b"])
                `shouldBe` Right (Set.fromList ["a", "b"])
            parseStored @(Set.Set Text) (toJSON [String "a", String "a"]) `shouldSatisfy` rejected

    describe "ST4 値オブジェクトの不変条件は復号でも守る" $ do
        it "rejects a zero or negative Positive and accepts a positive one" $ do
            parseStored @Positive (toStored (Money JPY 0)) `shouldSatisfy` rejected
            parseStored @Positive (toStored (Money JPY (-1))) `shouldSatisfy` rejected
            parseStored @Positive (toStored (Money JPY 1)) `shouldSatisfy` not . rejected
        it "rejects an empty reason, a reversed date range and a malformed id" $ do
            parseStored @Reason (String "  ") `shouldSatisfy` rejected
            parseStored @Reason (String "理由") `shouldSatisfy` not . rejected
            parseStored @DateRange (toStored (day 2027 2 1, day 2027 1 1)) `shouldSatisfy` rejected
            parseStored @DateRange (toStored (day 2027 1 1, day 2027 2 1)) `shouldSatisfy` not . rejected
            parseStored @(Id 'KFact) (String "not-a-uuid") `shouldSatisfy` rejected
        it "rejects a period whose month is not a month" $ do
            key <- expectJust "the period" (mkPeriodKey 2026 12)
            parseStored (toStored key) `shouldBe` Right key
            sequenceA_
                [ parseStored @PeriodKey
                    (object ["tag" .= String "PeriodKey", "contents" .= [Number 2026, Number month]])
                    `shouldSatisfy` rejected
                | month <- [0, 13]
                ]
        it "rejects a rule set that holds the same version of a rule twice" $ do
            set <- bundledRules
            let
                doubled = atKey "storedRules" \case
                    Array rules -> toJSON (toList rules <> toList rules)
                    other -> other
            parseStored (toStored set) `shouldBe` Right set
            parseStored @RuleSet (doubled (toStored set)) `shouldSatisfy` rejected
        it "keeps amounts beyond Int64 exactly" $ do
            let
                huge = Money JPY (2 ^ (70 :: Int))
            parseStored (toStored huge) `shouldBe` Right huge

        it "round-trips the full Word64 range and rejects values outside it" $ do
            let
                largest = maxBound :: Word64
            parseStored (toStored largest) `shouldBe` Right largest
            parseStored @Word64 (Number (-1)) `shouldSatisfy` rejected
            parseStored @Word64 (Number 1.5) `shouldSatisfy` rejected
            parseStored @Word64 (Number 18446744073709551616) `shouldSatisfy` rejected

    describe "DR-052 用途とアルゴリズム ID を持つハッシュ" $ do
        let
            hex = T.replicate 64 "a"
            stored alg = object ["alg" .= String alg, "value" .= String hex]
        it "writes the algorithm id with the value" $
            toStored (sha256Text "abc" :: ContentHash)
                `shouldBe` object
                    [ "alg" .= String "sha256/evidence/1"
                    , "value" .= String "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad"
                    ]
        it "reads the hash of its own purpose and algorithm" $
            (digestHex <$> parseStored @ContentHash (stored "sha256/evidence/1")) `shouldBe` Right hex
        it
            "E8 CR5 rejects a hash of another purpose, an unknown algorithm or version, and a malformed value"
            $ do
                parseStored @ContentHash (stored "sha256/tx/1") `shouldSatisfy` rejected
                parseStored @TxDigest (stored "sha256/evidence/1") `shouldSatisfy` rejected
                parseStored @ContentHash (stored "sha512/evidence/1") `shouldSatisfy` rejected
                parseStored @ContentHash (stored "sha256/evidence/2") `shouldSatisfy` rejected
                parseStored @ContentHash (object ["alg" .= String "sha256/evidence/1", "value" .= String "abc"])
                    `shouldSatisfy` rejected
                parseStored @ContentHash (String hex) `shouldSatisfy` rejected
        it
            "E8 never equates hashes of the same value under different purposes (a different type) nor different values"
            $ do
                (parseSha256 hex :: Maybe ContentHash) `shouldBe` parseSha256 (T.toUpper hex)
                (parseSha256 hex :: Maybe ContentHash) `shouldNotBe` parseSha256 (T.replicate 64 "b")
                fmap digestHex (parseSha256 hex :: Maybe TxDigest)
                    `shouldBe` fmap digestHex (parseSha256 hex :: Maybe ContentHash)
