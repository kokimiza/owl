{- | 抹消できる値（設計書 9.15.3、DEC-031）を、署名の対象と、署名の外に置く値に分ける。

Tx のイベントの中の自由記述の文字列（'Domain.Redaction.redactableFields' の欄）は、署名する body では
ソルト付きのハッシュ @{"alg": "sha256/redaction/1", "value": 16 進}@ に置き換え、値はソルトと一緒に同じ保存オブジェクトの
@values@（署名の外、暗号化の中）に置く。値を消しても body は変わらないので、署名・TxDigest・Tx DAG はそのまま通る。

値の番号は、イベントを欄の名前の順にたどった順番（0 から）。
-}
module Infrastructure.Codec.Redactable
    ( SaltSeed
    , newSaltSeed
    , SealedBody (..)
    , plainBody
    , sealBody
    , sealedCount
    , FilledBody (..)
    , fillBody
    , eraseValues
    , Slot (..)
    , slotsOf
    , concealSlots
    , replaceSlots
    , erasedText
    )
where

import Control.Monad (unless)
import Control.Monad.State.Strict (StateT (..), evalState, get, lift, put, runStateT, state)
import Crypto.Random (getRandomBytes)
import Data.Aeson (Value (..))
import Data.ByteString (ByteString)
import Data.Foldable (toList)
import Data.Map.Strict (Map)
import Data.Set (Set)
import Data.Text (Text)

import Data.Aeson qualified as Aeson
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE

import Domain.Redaction (ValueNature, redactableFields)
import Domain.Shared.Digest (Digest, HashPurpose (RedactionPurpose), sha256)
import Infrastructure.Codec (Stored (..), parseStored)

import Domain.Shared.Digest qualified as Digest


{- | Tx ごとのソルトのもと（256 ビットの乱数）。値ごとのソルトをここから作る。もと自体はどこにも保存しない
（値を消した後に、残ったハッシュから値を総当たりで確かめられないようにする）。
-}
newtype SaltSeed = SaltSeed ByteString


newSaltSeed :: IO SaltSeed
newSaltSeed = SaltSeed <$> getRandomBytes 32


-- | 保存オブジェクトに入れる形：署名する body と、署名の外に置く値（なければ 'Nothing'）。
data SealedBody = SealedBody {
    signedBody :: Value
    , sealedValues :: Maybe Value
    }
    deriving stock (Eq, Show)


-- | 値の数。
sealedCount :: SealedBody -> Int
sealedCount body = case sealedValues body of
    Just (Array xs) -> length xs
    _ -> 0


-- | 抹消できる値を持たない body（Manifest・Attestation・統合 Tx など）。
plainBody :: Value -> SealedBody
plainBody body = SealedBody body Nothing


-- | Tx の body を、署名する形と値に分ける。同じ 'SaltSeed' なら同じ結果になる（承認した内容と保存する内容をそろえる）。
sealBody :: SaltSeed -> Value -> SealedBody
sealBody (SaltSeed seed) body = SealedBody signed (if null values then Nothing else Just (Aeson.toJSON (reverse values)))
    where
        (signed, (_, values)) = runIdentityState (overSlots salted body) (0 :: Int, [])
        salted _ = \case
            String text -> state \(n, done) ->
                let
                    salt = T.take 32 (Digest.digestHex (saltDigest n))
                in
                    (toStored (redactionHash salt text), (n + 1, Aeson.toJSON [salt, text] : done))
            other -> pure other
        -- もとは 32 バイト固定なので、番号をつないでも別の組と同じ列にならない
        saltDigest n = sha256 (seed <> TE.encodeUtf8 (T.show n)) :: Digest 'RedactionPurpose
        runIdentityState m s = evalState ((,) <$> m <*> get) s


redactionHash :: Text -> Text -> Digest 'RedactionPurpose
redactionHash salt text = sha256 (TE.encodeUtf8 (salt <> text))


-- | 値を body に戻した形。消えている値は 'erasedText' にし、その番号と、値の数（消えたものを含む）を持つ。
data FilledBody = FilledBody {
    filledBody :: Value
    , filledSlots :: Int
    , filledErased :: Set Int
    }
    deriving stock (Eq, Show)


-- | 抹消した値の代わりに示す文字列。
erasedText :: Text
erasedText = "REDACTED"


{- | 値を body に戻す。すべての値がハッシュと一致し、余りも不足もないことを確かめる。ハッシュにしていない値が
署名の対象に残っていれば（消せない値になるので）拒否する。
-}
fillBody :: SealedBody -> Either String FilledBody
fillBody (SealedBody signed values) = do
    stored <- case values of
        Nothing -> Right []
        Just (Array xs) | not (null xs) -> Right (toList xs)
        Just _ -> Left "値の欄が不正"
    (body, (n, erased, rest)) <- runStateT (overSlots filled signed) (0, [], stored)
    unless (null rest) (Left "値が余分")
    pure (FilledBody body n (Set.fromList erased))
    where
        filled _ = \case
            String _ -> lift (Left "抹消できる値がハッシュになっていない")
            hashed -> do
                expected <-
                    lift (parseStored hashed) :: StateT (Int, [Int], [Value]) (Either String) (Digest 'RedactionPurpose)
                get >>= \case
                    (_, _, []) -> lift (Left "値が足りない")
                    (n, erased, value : rest) -> case value of
                        Null -> String erasedText <$ put (n + 1, n : erased, rest)
                        Array parts
                            | [String salt, String text] <- toList parts
                            , T.length salt == 32
                            , redactionHash salt text == expected ->
                                String text <$ put (n + 1, erased, rest)
                        _ -> lift (Left "値がハッシュと一致しない")


-- | 指定した番号の値を消す。
eraseValues :: Set Int -> Value -> Value
eraseValues targets = \case
    Array xs -> Aeson.toJSON [if n `Set.member` targets then Null else x | (n, x) <- zip [0 ..] (toList xs)]
    other -> other


-- | 抹消できる値の一つ：番号・イベントの番号（Tx の中の順）・欄の名前・文字列。
data Slot = Slot {
    slotNumber :: Int
    , slotEvent :: Int
    , slotField :: Text
    , slotText :: Text
    }
    deriving stock (Eq, Show)


-- | 値を戻したイベント（'toStored' の形。Tx の中の順）の、抹消できる値の一覧。
slotsOf :: [Value] -> [Slot]
slotsOf events = zipWith (\n (event, field, text) -> Slot n event field text) [0 ..] do
    (i, event) <- zip [0 ..] events
    (field, String text) <- reverse (evalState (overValue note event >> get) [])
    pure (i, field, text)
    where
        note field value = state \seen -> (value, (field, value) : seen)


-- | 指定した番号の値を 'erasedText' に置き換えたイベント（'toStored' の形。Tx の中の順）。番号は 'slotsOf' と同じ。
concealSlots :: Set Int -> [Value] -> [Value]
concealSlots targets = replaceSlots \n text -> if n `Set.member` targets then erasedText else text


-- | 抹消できる値の文字列を、番号に応じて置き換えたイベント。番号は 'slotsOf' と同じ。
replaceSlots :: (Int -> Text -> Text) -> [Value] -> [Value]
replaceSlots replacing events = evalState (traverse (overValue replaced) events) 0
    where
        replaced _ = \case
            String text -> state \n -> (String (replacing n text), n + 1)
            other -> state \n -> (other, n + 1)


-- | body の @events@ の中の、抹消できる値をすべてたどる。
overSlots :: Applicative f => (Text -> Value -> f Value) -> Value -> f Value
overSlots f = \case
    Object o
        | Just events <- KeyMap.lookup "events" o ->
            (\e -> Object (KeyMap.insert "events" e o)) <$> overValue f events
    other -> pure other


-- | 欄の名前の順にたどる（番号がどの端末でも同じになる）。空の文字列は値として数えない。
overValue :: Applicative f => (Text -> Value -> f Value) -> Value -> f Value
overValue f = go
    where
        go = \case
            Object o ->
                Object . KeyMap.fromMap . Map.fromDistinctAscList
                    <$> traverse field (Map.toAscList (KeyMap.toMap o))
            Array xs -> Array <$> traverse go xs
            other -> pure other
        field (key, value) = case Map.lookup key fields of
            Just name -> (key,) <$> leaf name value
            Nothing -> (key,) <$> go value
        leaf name = \case
            Null -> pure Null
            String "" -> pure (String "")
            Array xs -> Array <$> traverse (leaf name) xs
            value -> f name value


fields :: Map Aeson.Key Text
fields =
    Map.fromList [(Key.fromText name, name) | (name, _ :: ValueNature) <- Map.toList redactableFields]
