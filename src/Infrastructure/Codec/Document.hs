{- | イベントと、eyrie に渡す文書の変換（packages/eyrie/docs/design/08-owl.md 8.10）。

文書は、'toStored' の形を種類の名前と中身に分けたもの。抹消できる欄（'redactableFields'）の空でない文字列だけを、
eyrie が抹消できる値として別に置く。
-}
module Infrastructure.Codec.Document
    ( toDocument
    , fromDocument
    , writtenText
    , markOf
    , storedDocument
    , fromStoredDocument
    , typedAs
    , isCurrent
    )
where

import Data.Aeson (Value (Array, Bool, Number, Object, String), (.=))
import Data.Aeson.Types (parseEither)
import Data.ByteArray.Encoding (Base (Base16), convertToBase)
import Data.Foldable (toList)
import Data.Text (Text)
import Eyrie
    ( DigestName (..)
    , Document (..)
    , Int53
    , Plain
    , Typed (..)
    , ValueRef (..)
    , commitIdBytes
    , digestName
    , fieldName
    , fieldNameText
    , fromInt53
    , int53
    )

import Data.Aeson qualified as Aeson
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Steady.Utf8 qualified as Utf8

import Domain.Event (DomainEvent)
import Domain.Redaction (redactableFields)
import Infrastructure.Codec


-- | イベントのほかの値の文書。抹消できる値は持たせない。
storedDocument :: Stored a => a -> Either String (Document r)
storedDocument value = written (toStored value) >>= traverse (const (Left "抹消できない所に、抹消できる値がある"))


fromStoredDocument :: Stored a => Document r -> Either String a
fromStoredDocument document = plainly document >>= parseStored


-- | 文書で書けない値（53 ビットに収まらない整数など）があれば、書かずに理由を返す。
toDocument :: DomainEvent -> Either String (Typed Plain)
toDocument event = case toStored event of
    Object o
        | [("contents", contents), ("tag", String name)] <- KeyMap.toAscList o ->
            written contents >>= typedAs name
    _ -> Left "種類の名前と中身に分けられない"


-- | イベントの形式の版を付ける。
typedAs :: Text -> Document r -> Either String (Typed r)
typedAs name contents = (\current -> Typed name current contents) <$> whole (toInteger eventVersion)


isCurrent :: Typed r -> Bool
isCurrent = (== toInteger eventVersion) . fromInt53 . typeVersion


written :: Value -> Either String (Document Plain)
written = \case
    Aeson.Null -> Right Null
    Bool flag -> Right (Flag flag)
    String text -> Right (Written text)
    number@(Number _) -> Small <$> (parseEither Aeson.parseJSON number >>= whole)
    Array items -> List <$> traverse written (toList items)
    Object o -> Fields . Map.fromList <$> traverse field (KeyMap.toList o)
    where
        field (key, value) = do
            let
                name = Key.toText key
            allowed <- maybe (Left ("欄の名前に使えない：" <> T.unpack name)) Right (fieldName name)
            (allowed,) <$> (if isErasable name then apart name value else written value)
        apart name = \case
            Aeson.Null -> Right Null
            String "" -> Right (Written "")
            String text -> Right (Redactable (Written text))
            Array items -> List <$> traverse (apart name) (toList items)
            _ -> Left ("抹消できる欄が文字列でない：" <> T.unpack name)


whole :: Integer -> Either String Int53
whole n = maybe (Left "整数が 53 ビットに収まらない") Right (int53 n)


isErasable :: Text -> Bool
isErasable name = Map.member name redactableFields


{- | 文書からイベントを読む。抹消できる値は、@reading@ で文字列にする（中身を持つ文書なら 'writtenText'、
参照を持つ文書なら 'markOf'）。

抹消できる欄にそのまま書いた文字列は、消せない値になるので断る。ほかの欄に置いた抹消できる値も、消すと数字や
関係が失われるので断る。
-}
fromDocument :: (r -> Either String Text) -> Typed r -> Either String DomainEvent
fromDocument reading (Typed name typed contents) = do
    parseEither (version "イベントの版" eventVersion) (fromInteger (fromInt53 typed))
    value <- valueFrom (Just reading) contents
    parseStored (Aeson.object ["tag" .= name, "contents" .= value])


plainly :: Document r -> Either String Value
plainly = valueFrom Nothing


-- | 抹消できる値を読む関数がなければ、どこにも置かせない。
valueFrom :: Maybe (r -> Either String Text) -> Document r -> Either String Value
valueFrom reading = stored
    where
        stored = \case
            Null -> Right Aeson.Null
            Flag flag -> Right (Bool flag)
            Small n -> Right (Aeson.toJSON (fromInt53 n))
            Written text -> Right (String text)
            List items -> Aeson.toJSON <$> traverse stored items
            Fields fields -> Object . KeyMap.fromList <$> traverse field (Map.toList fields)
            Redactable _ -> Left "抹消できない欄に、抹消できる値がある"
        field (allowed, document) = do
            let
                key = fieldNameText allowed
            (Key.fromText key,) <$> (if isErasable key then joined key document else stored document)
        joined key = \case
            Null -> Right Aeson.Null
            Written "" -> Right (String "")
            List items -> Aeson.toJSON <$> traverse (joined key) items
            Redactable r | Just read' <- reading -> String <$> read' r
            _ -> Left ("抹消できる値になっていない：" <> T.unpack key)


-- | 抹消できる値の中身。空でない文字列だけを置ける。
writtenText :: Plain -> Either String Text
writtenText = \case
    Written text | not (T.null text) -> Right text
    _ -> Left "抹消できる値が、空でない文字列でない"


{- | 抹消できる値の代わりに規則へ渡す目印：@方式:コミット\/番号@。値の参照ごとに違う文字列になるので、違う値を同じ文と
見なすことがない。
-}
markOf :: ValueRef -> Text
markOf (ValueRef commit number) =
    method
        <> ":"
        <> Utf8.decodeUtf8 (convertToBase Base16 (commitIdBytes commit))
        <> "/"
        <> T.show number
    where
        DigestName method = digestName commit
