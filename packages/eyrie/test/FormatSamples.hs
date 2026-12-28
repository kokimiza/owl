-- | 形式の試験で使う、決まった値と生成器。
module FormatSamples
    ( expected
    , theRecord
    , theKey
    , aKey
    , theSecret
    , nameOf
    , saltOf
    , nonceOf
    , referenceOf
    , severalOf
    , signatureBy
    , checkedBy
    , sealed
    , opened
    , openedCommit
    , sealedBytes
    , plainValue
    , redactableValue
    , anyBody
    , eventsBody
    , isLeftWith
    )
where

import Data.ByteString (ByteString)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict (Map)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Test.Hspec
import Test.QuickCheck hiding (Small)

import Data.ByteArray qualified as BA
import Data.ByteString qualified as BS
import Data.IntSet qualified as IntSet
import Data.Map.Strict qualified as Map
import Data.Text qualified as T

import Eyrie.Commit (CommitId, Principal (..), commitId)
import Eyrie.Digest
import Eyrie.Document
import Eyrie.Failure
import Eyrie.Format.Body
import Eyrie.Format.Commit
import Eyrie.Format.Envelope
import Eyrie.Format.Fields (Reference)
import Eyrie.Format.Signature
import Eyrie.Name


-- | 固定の試験データの組み立てにだけ使う。
expected :: String -> Maybe a -> a
expected what = fromMaybe (errorWithoutStackTrace ("試験データを作れない：" <> what))


theRecord :: RecordName
theRecord = expected "記録の名前" (recordName (BS.replicate 16 0x11))


aKey :: Int -> RecordKey
aKey n = expected "鍵" (recordKey (BA.convert (BS.replicate 32 (fromIntegral n))))


theKey :: RecordKey
theKey = aKey 0x22


theSecret :: RootSecret
theSecret = expected "根の秘密" (rootSecret (BS.replicate 32 0x33))


nameOf :: Int -> Name
nameOf n = expected "名前" (mkName (BS.replicate 15 0x44 <> BS.singleton (fromIntegral n)))


saltOf :: Int -> Salt
saltOf n = expected "ソルト" (mkSalt (BS.replicate 31 0x55 <> BS.singleton (fromIntegral n)))


nonceOf :: Int -> Nonce
nonceOf n = expected "使い捨ての値" (mkNonce (BS.replicate 23 0x66 <> BS.singleton (fromIntegral n)))


referenceOf :: Int -> Reference
referenceOf n =
    ( expected "識別子" (commitId sha256Commit (BS.replicate 31 0x77 <> BS.singleton (fromIntegral n)))
    , nameOf n
    )


severalOf :: [Int] -> Several
severalOf = expected "二つ以上の親" . several . Map.fromList . fmap referenceOf


-- | 試験専用の署名。鍵を知らなければ作れない形だけを真似る。
signatureBy :: ByteString -> SignedMessage -> Signature
signatureBy key (SignedMessage message) = Signature "sample/1" (hashFor "sample-signature" [key, message])


checkedBy :: ByteString -> SignedMessage -> Signature -> Checked
checkedBy key message signature
    | signatureScheme signature /= "sample/1" = UnknownScheme
    | signature == signatureBy key message = Genuine
    | otherwise = Forged


-- | 本文に署名して（統合を除く）、封をする手前まで。
sealed :: Body (Salt, Plain) -> Either Unwritable (Commit Unverified)
sealed body = do
    prepared <- prepare standardMethods body
    let
        identity = preparedIdentity prepared
        signatures =
            [ signatureBy (keyFor n) (messageOf "sample/1" identity)
            | (n, _) <- zip [0 ..] (signersIn identity body)
            ]
    maybe (Left (WouldNotRead (Broken Misshapen))) Right (close signatures prepared)
    where
        keyFor :: Int -> ByteString
        keyFor n = if n == 0 then "author" else "cosigner"


sealedBytes :: Body (Salt, Plain) -> Either Unwritable ByteString
sealedBytes body = sealed body >>= sealCommit theKey (nonceOf 0)


opened :: ByteString -> Either Unreadable (Commit Unverified)
opened = openCommit standardMethods theKey theRecord


openedCommit :: Body (Salt, Plain) -> IO (Commit Unverified)
openedCommit body = do
    bytes <- either (fail . show) pure (sealedBytes body)
    either (fail . show) pure (opened bytes)


isLeftWith :: (Eq a, Show a) => Either a b -> a -> Expectation
isLeftWith result reason = either Just (const Nothing) result `shouldBe` Just reason


eventsBody :: NonEmpty (Typed (Salt, Plain)) -> Body (Salt, Plain)
eventsBody events =
    Body
        theRecord
        (nameOf 9)
        sha256Commit
        (EventsBody (Byline (referenceOf 1, 0) Map.empty) IntSet.empty (referenceOf 2) events Null)


anyText :: Gen Text
anyText =
    T.pack
        <$> resize
            12
            ( listOf
                ( frequency
                    [ (6, choose (' ', '~'))
                    , (2, choose ('\0', '\x1f'))
                    , (1, elements "\"\\/\x7f")
                    , (2, elements "日本語é😀\x10ffff\xfffd")
                    ]
                )
            )


anyInt53 :: Gen Int53
anyInt53 =
    expected "整数" . int53
        <$> oneof
            [ choose (-20, 20)
            , elements [2 ^ (53 :: Int) - 1, 1 - 2 ^ (53 :: Int)]
            , choose (-(10 ^ (15 :: Int)), 10 ^ (15 :: Int))
            ]


anyField :: Gen FieldName
anyField = expected "欄の名前" . fieldName . T.pack <$> resize 4 (listOf1 (elements "abzAZ09_-"))


documentWith :: [(Int, Gen (Document r))] -> Int -> Gen (Document r)
documentWith leaves size = frequency (scalars <> leaves <> containers)
    where
        scalars =
            [ (1, pure Null)
            , (1, Flag <$> arbitrary)
            , (2, Small <$> anyInt53)
            , (3, Written <$> anyText)
            ]
        containers
            | size <= 0 = []
            | otherwise =
                [(3, List <$> children), (3, Fields . Map.fromList <$> small ((,) <$> anyField <*> child))]
        child = documentWith leaves (size `div` 2)
        children = small child
        small :: Gen a -> Gen [a]
        small g = choose (0, 4) >>= \n -> vectorOf n g


plainValue :: Gen Plain
plainValue = documentWith [] 8


redactableValue :: Gen (Document (Salt, Plain))
redactableValue = documentWith [(3, Redactable <$> ((,) . saltOf <$> choose (0, 255) <*> plainValue))] 8


anyBody :: Gen (Body (Salt, Plain))
anyBody = settled <$> (Body theRecord . nameOf <$> choose (0, 255) <*> pure sha256Commit <*> content)
    where
        -- 統合の名前は、親から決まる
        settled body = case bodyContent body of
            MergeBody joined -> mergeOf theSecret theRecord joined
            _ -> body
        content =
            oneof
                [ RootBody theSecret <$> index <*> events <*> redactableValue
                , EventsBody
                    <$> byline
                    <*> newcomers
                    <*> (referenceOf <$> choose (0, 255))
                    <*> events
                    <*> redactableValue
                , MergeBody <$> parents
                , ResolutionBody <$> byline <*> parents <*> commits <*> redactableValue <*> redactableValue
                ]
        index = choose (0, 5)
        newcomers = IntSet.fromList <$> (choose (0, 2) >>= \n -> vectorOf n index)
        byline = do
            by <- (,) . referenceOf <$> choose (0, 255) <*> index
            others <- choose (0, 2) >>= \n -> vectorOf n ((,) . referenceOf <$> choose (0, 255) <*> index)
            pure
                (Byline by (Map.fromList [(Principal i at, held) | ((i, held), at) <- others, ((i, held), at) /= by]))
        events = (\e es -> e :| take 3 es) <$> event <*> listOf event
        event = Typed <$> anyText <*> anyInt53 <*> redactableValue
        commits =
            Map.fromList . fmap referenceOf <$> (choose (0, 3) >>= \n -> vectorOf n (choose (0, 255)))
                :: Gen (Map CommitId Name)
        parents = severalOf . ([1, 2] <>) . take 2 <$> listOf (choose (0, 255))
