-- | 抹消できる値を署名の対象から分ける形（設計書 9.15.3、DEC-031）。
module Infrastructure.Codec.RedactableSpec (spec) where

import Data.Aeson (Value (..), object, (.=))
import Data.Data (Proxy (..), typeRep, typeRepArgs)
import Data.Either (isLeft)
import Data.Foldable (for_, toList)
import Data.Set (Set)
import Data.Text (Text)
import Test.Hspec

import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteString.Lazy qualified as LBS
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE

import Domain.Book (TxHeader (..))
import Domain.Event (DomainEvent (..))
import Domain.Master.Counterparty (CounterpartyEvent (..))
import Domain.Redaction (redactableFields)
import Domain.Shared.Epoch (Epoch (..))
import Domain.Shared.Id (Id (..))
import Infrastructure.Codec (canonicalJson, decodeTxBody, encodeTxBody, toStored)
import Infrastructure.Codec.Redactable
import Support.Fixtures (expectRight, mkId, reason)
import Support.History (History (..), richHistory)
import Support.Store (testPeer)
import Support.TypeWalk

import Domain.Shared.Digest qualified as Digest


-- | 自由記述の欄・それ以外の欄・配列・空の文字列・ない値を含む body。
sample :: Value
sample =
    object
        [ "actor" .= object ["description" .= ("イベントの外" :: Text)]
        , "events"
            .= [ object
                    [ "tag" .= ("Fact" :: Text)
                    , "description" .= ("山田太郎の治療費" :: Text)
                    , "items" .= (["診察", ""] :: [Text])
                    , "contract" .= Null
                    , "amount" .= ("1200" :: Text)
                    ]
               , object ["lines" .= [object ["liMemo" .= ("内緒のメモ" :: Text)]]]
               ]
        ]


bytesOf :: Value -> Text
bytesOf = TE.decodeUtf8Lenient . LBS.toStrict . canonicalJson


withValues :: (Value -> Value) -> SealedBody -> SealedBody
withValues change sealed = sealed {sealedValues = change <$> sealedValues sealed}


-- | 抹消の対象にしないと決めた文字列（9.15.1）。識別子・名称・規則と判断の根拠・理由。
keptTexts :: Set String
keptTexts =
    Set.fromList
        [ "AccountRenamed"
        , "Ack"
        , "ActorRegistered"
        , "ChangeTimeZone"
        , "Condition"
        , "CustomBasis"
        , "Declared"
        , "DeductionNeedsReview"
        , "DimensionRegistered"
        , "Entity"
        , "FiscalYearId"
        , "ImportBatch"
        , "InvoiceRegistrationNumber"
        , "LabelName"
        , "Measure"
        , "Named"
        , "NewActor"
        , "NoPosting"
        , "NotPerformed"
        , "OtherAcquisition"
        , "OtherBusinessDocument"
        , "OtherException"
        , "OtherFact"
        , "OtherFactor"
        , "OtherFailure"
        , "OtherMeasure"
        , "OtherTreatment"
        , "PeriodId"
        , "PolicyId"
        , "PostingKey"
        , "ProductionProjectAbandoned"
        , "ProfileRef"
        , "QualitativeFactor"
        , "Reason"
        , "RenameBook"
        , "Rule"
        , "RuleException"
        , "RuleId"
        , "RuleSetVersion"
        , "ScanValueUnknown"
        , "StorageIdentity"
        , "SubaccountChanged"
        , "System"
        , "TaxDeadlineKey"
        , "TaxPeriodId"
        , "addressLines"
        , "agentName"
        , "assessmentBasis"
        , "assessmentEvaluator"
        , "assessmentManagementPlan"
        , "assessmentPeriodLabel"
        , "authority"
        , "avName"
        , "beLabel"
        , "bookName"
        , "businessName"
        , "calculationInputs"
        , "calculationMethod"
        , "calculationSteps"
        , "changeReason"
        , "checkId"
        , "checkNumber"
        , "checkSource"
        , "closureReason"
        , "code"
        , "departmentCode"
        , "departmentName"
        , "dfRegistrationNumber"
        , "differenceLabel"
        , "digestHex"
        , "displayTimeZone"
        , "drId"
        , "estimateAssumptions"
        , "estimateBasis"
        , "estimateConstraintReason"
        , "estimateName"
        , "estimateUnit"
        , "externalRef"
        , "figureKey"
        , "figureLabel"
        , "inputBasisFacts"
        , "jtDescription"
        , "jtName"
        , "jtSearchTerms"
        , "legalName"
        , "locationCustodian"
        , "name"
        , "newCredentialLabel"
        , "officeName"
        , "postalCode"
        , "provision"
        , "rcDescriptionContains"
        , "recordDetail"
        , "redactedField"
        , "reportNotes"
        , "reportTitle"
        , "returnKindLabel"
        , "returnReason"
        , "riDescription"
        , "ruleName"
        , "scanDevice"
        , "scanDocumentSize"
        , "statementLimitations"
        , "storedArtifactMediaType"
        , "subaccountCode"
        , "subaccountName"
        , "title"
        , "url"
        , "valueCode"
        , "valueName"
        , "verificationMethod"
        ]


spec :: Spec
spec = describe "Infrastructure.Codec.Redactable" $ do
    describe "9.15.3 値を署名の対象から分ける" $ do
        it "signs only the hashes: no redactable text is left in the signed body, and the rest is untouched" $ do
            sealed <- (`sealBody` sample) <$> newSaltSeed
            for_ ["山田太郎", "診察", "内緒"] \secret ->
                bytesOf (signedBody sealed) `shouldSatisfy` (not . T.isInfixOf secret)
            for_ ["1200", "イベントの外", "sha256/redaction/1"] \kept ->
                bytesOf (signedBody sealed) `shouldSatisfy` T.isInfixOf kept
            sealedCount sealed `shouldBe` 3
        it "gives the body back exactly, with nothing erased" $ do
            sealed <- (`sealBody` sample) <$> newSaltSeed
            fillBody sealed `shouldBe` Right (FilledBody sample 3 Set.empty)
        it "leaves a body without redactable text alone, with no values field" $
            do
                sealed <- (`sealBody` object ["events" .= [object ["amount" .= ("1" :: Text)]]]) <$> newSaltSeed
                sealed `shouldBe` plainBody (object ["events" .= [object ["amount" .= ("1" :: Text)]]])
        it
            "gives the same form for the same seed (what the user approved is what is saved), and another for a new seed"
            $ do
                seed <- newSaltSeed
                other <- newSaltSeed
                sealBody seed sample `shouldBe` sealBody seed sample
                signedBody (sealBody seed sample) `shouldNotBe` signedBody (sealBody other sample)
        it "salts equal texts differently, so equal hashes do not reveal equal texts" $ do
            sealed <-
                (`sealBody` object ["events" .= [object ["items" .= (["同じ", "同じ"] :: [Text])]]]) <$> newSaltSeed
            case sealedValues sealed of
                Just (Array xs) | [a, b] <- toList xs -> a `shouldNotBe` b
                other -> expectationFailure (show other)

    describe "9.15.3 値の抹消" $ do
        it "erases the chosen value only, and the signed body does not change" $ do
            sealed <- (`sealBody` sample) <$> newSaltSeed
            let
                erased = withValues (eraseValues (Set.singleton 0)) sealed
            signedBody erased `shouldBe` signedBody sealed
            filled <- expectRight "a value" (fillBody erased)
            filledErased filled `shouldBe` Set.singleton 0
            filledSlots filled `shouldBe` 3
            bytesOf (filledBody filled) `shouldSatisfy` T.isInfixOf erasedText
            bytesOf (filledBody filled) `shouldSatisfy` T.isInfixOf "内緒のメモ"
            maybe "" bytesOf (sealedValues erased) `shouldSatisfy` (not . T.isInfixOf "山田太郎")
        it "erases the salt together with the text (what is left cannot be used to test a guess)" $ do
            sealed <- (`sealBody` object ["events" .= [object ["memo" .= ("秘" :: Text)]]]) <$> newSaltSeed
            sealedValues (withValues (eraseValues (Set.singleton 0)) sealed) `shouldBe` Just (Array (pure Null))

    describe "9.15.3 値とハッシュの照合" $ do
        it "refuses a changed text, a changed salt, a missing value, an extra value and a malformed one" $ do
            sealed <- (`sealBody` sample) <$> newSaltSeed
            let
                edit f = withValues (\case Array xs -> toStoredList (f (toList xs)); v -> v) sealed
                toStoredList = Array . foldMap pure
                first' f = \case x : rest -> f x : rest; [] -> []
                part n new = \case
                    Array xs
                        | [a, b] <- toList xs -> toStoredList (if n == (0 :: Int) then [String new, b] else [a, String new])
                    v -> v
            for_
                [ edit (first' (part 1 "別の文"))
                , edit (first' (part 0 (T.replicate 32 "0")))
                , edit (first' (part 0 ""))
                , edit (drop 1)
                , edit (<> [Null])
                , edit (first' (const (String "x")))
                , edit reverse
                , sealed {sealedValues = Nothing}
                , sealed {sealedValues = Just (Array mempty)}
                , sealed {sealedValues = Just (String "x")}
                ]
                \variant -> fillBody variant `shouldSatisfy` isLeft
        it "refuses a redactable text that was signed as it is (it could never be erased)" $
            fillBody (plainBody sample) `shouldSatisfy` isLeft
        it "refuses values on a body that has none" $
            fillBody (SealedBody (object ["note" .= ("x" :: Text)]) (Just (Array (pure Null))))
                `shouldSatisfy` isLeft

    describe "9.15.1 実際の Tx の全種類のイベント" $ do
        it
            "gives every Tx of the closing history back, erased or not (no typed value sits in a redactable field)"
            $ do
                h <- richHistory
                counts <- traverse roundTrip (historyTxs h)
                sum counts `shouldSatisfy` (> 20)
        it "decides for every text an event can hold whether it can be erased" $ do
            (shapes, unwalked) <-
                reachableShapes [Sample (CounterpartyEvent (CounterpartyReactivated (mkId 1) (reason "x")))]
            unwalked `shouldBe` []
            let
                isText t = t == typeRep (Proxy @Text) || any isText (typeRepArgs t)
                texts =
                    [ (key, shapeType s)
                    | s <- shapes
                    , shapeConstructor s /= ":|"
                    , any isText (shapeArguments s)
                    , (key, t) <-
                        if null (shapeFields s)
                            then [(shapeConstructor s, typeRep (Proxy @Text))]
                            else zip (shapeFields s) (shapeArguments s)
                    , isText t
                    ]
                erasable = Map.keysSet redactableFields
            [ place | place@(key, _) <- texts, T.pack key `Set.notMember` erasable, key `Set.notMember` keptTexts
              ]
                `shouldBe` []
            -- 表には、イベントに現れる欄だけを載せる（綴りの誤りで消せない欄を作らない）
            Set.toList (erasable `Set.difference` Set.fromList [T.pack key | (key, _) <- texts]) `shouldBe` []
            Set.toList (keptTexts `Set.difference` Set.fromList (map fst texts)) `shouldBe` []
        it "lists the values in the same order as the stored numbers" $ do
            h <- richHistory
            for_ (historyTxs h) \(header, events) -> do
                body <- expectRight "a value" (bodyOf header (toList events))
                sealed <- (`sealBody` body) <$> newSaltSeed
                let
                    texts = case sealedValues sealed of
                        Just (Array xs) -> [t | Array v <- toList xs, String t <- drop 1 (toList v)]
                        _ -> []
                    slots = slotsOf (map toStored (toList events))
                map slotText slots `shouldBe` texts
                map slotNumber slots `shouldBe` [0 .. length texts - 1]
                filter ((`Map.notMember` redactableFields) . slotField) slots `shouldBe` []
    where
        bodyOf (header :: TxHeader) =
            encodeTxBody (Just . (\(Id u) -> Digest.sha256Text (T.pack (show u)))) testPeer (Epoch 1) header
        roundTrip (header, events) = do
            body <- expectRight "a value" (bodyOf header (toList events))
            sealed <- (`sealBody` body) <$> newSaltSeed
            whole <- expectRight "a value" (fillBody sealed)
            filledBody whole `shouldBe` body
            -- 値をすべて消しても、Tx として読める（識別子・日付・金額など、形の決まった値を消していない）
            let
                everything = Set.fromList [0 .. sealedCount sealed - 1]
            gone <- expectRight "a value" (fillBody (withValues (eraseValues everything) sealed))
            filledErased gone `shouldBe` everything
            _ <- expectRight "a value" (decodeTxBody (filledBody gone))
            case (signedBody sealed, body) of
                (Object a, Object b) -> KeyMap.delete "events" a `shouldBe` KeyMap.delete "events" b
                other -> expectationFailure (show other)
            pure (sealedCount sealed)
