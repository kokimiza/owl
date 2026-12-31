{- | 記録の付随情報と、eyrie に渡す文書の変換（packages/eyrie/docs/design/08-owl.md 8.10）。

誰として、いつ、どの権限を使って書いたかを置く。どれも書いた者の申告だが、署名の対象に含まれるので、後から変えられない。使った
権限は、eyrie が、書いた時点で持っていたことと、鍵を持つ主体なら署名があることを確かめる。

本人確認の段は置かない。使った権限から求める（"Domain.Authority.Speaker"）。
-}
module Infrastructure.Codec.Remark
    ( Remark (..)
    , toRemark
    , fromRemark
    )
where

import Control.Monad (guard, unless)
import Data.Char (ord)
import Data.Map.Strict (Map)
import Data.Set (Set)
import Data.Time.Calendar (fromGregorianValid)
import Data.Time.Clock (UTCTime (..), picosecondsToDiffTime)
import Data.Time.Format.ISO8601 (formatShowM, iso8601Format, iso8601ParseM)
import Eyrie (CommitId, Document (..), Plain, fieldName, fieldNameText)

import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Data.UUID.Types qualified as UUID

import Domain.Authority (Permission)
import Domain.Authority.Speaker (Speaker (..))
import Domain.Book.Step.Standpoint (Enrolled)
import Domain.Shared.Id (Id (..), parseId)
import Infrastructure.Codec.Document (fromStoredDocument, storedDocument)


data Remark = Remark {
    saidAs :: Speaker
    , saidAt :: UTCTime
    , using :: Map (Enrolled CommitId) (Set Permission)
    -- ^ 使った権限。最初の記録では、書いた者もまだ登録されていないので、空にする
    }
    deriving stock (Eq, Show)


renderTime :: UTCTime -> Either String T.Text
renderTime time = maybe (Left "時刻を書けない") (Right . T.pack) (formatShowM iso8601Format time)


{- | 書き手が出力する UTC の通常秒だけを直接読む。日付は暦で検証し、小数は
末尾が 0 でない 1〜12 桁のときだけ正規形とする。うるう秒や別表記など、
この形に入らないものは ISO 8601 の復号と再符号化で拒否理由まで確かめる。
-}
canonicalTime :: String -> Maybe UTCTime
canonicalTime input = do
    (year, '-' : months) <- digits 4 input
    (month, '-' : days) <- digits 2 months
    (day, 'T' : hours) <- digits 2 days
    date <- fromGregorianValid (fromIntegral year) month day
    (hour, ':' : minutes) <- digits 2 hours
    (minute, ':' : secondsText) <- digits 2 minutes
    (second, suffix) <- digits 2 secondsText
    guard (hour < 24 && minute < 60 && second < 60)
    pico <- case suffix of
        "Z" -> Just 0
        '.' : rest -> fraction 12 0 rest
        _ -> Nothing
    let
        seconds = (hour * 60 + minute) * 60 + second
    pure (UTCTime date (picosecondsToDiffTime (fromIntegral seconds * 1000000000000 + pico)))
    where
        digits :: Int -> String -> Maybe (Int, String)
        digits count = consume count 0
            where
                consume 0 value rest = Just (value, rest)
                consume left value (ch : rest) = do
                    next <- digit ch
                    consume (left - 1) (value * 10 + next) rest
                consume _ _ [] = Nothing
        digit ch = do
            guard ('0' <= ch && ch <= '9')
            pure (ord ch - ord '0')
        fraction :: Int -> Integer -> String -> Maybe Integer
        fraction places value "Z" = do
            guard (value `mod` 10 /= 0)
            pure (value * 10 ^ places)
        fraction places value (ch : rest) | places > 0 = do
            next <- digit ch
            fraction (places - 1) (value * 10 + fromIntegral next) rest
        fraction _ _ _ = Nothing


toRemark :: Remark -> Either String (Document Plain)
toRemark remark = do
    speaker <- case saidAs remark of
        SaidToBe name -> object [("name", Written name)]
        RegisteredAs (Id actor) -> object [("actor", Written (UUID.toText actor))]
    time <- renderTime (saidAt remark)
    used <- storedDocument (using remark)
    object
        [ ("as", speaker)
        , ("at", Written time)
        , ("using", used)
        ]
    where
        object fields = Fields . Map.fromList <$> traverse (\(name, value) -> (,value) <$> named name) fields
        named name = maybe (Left ("欄の名前に使えない：" <> T.unpack name)) Right (fieldName name)


{- | 付随情報を読む。余分な欄も、同じ意味の別の書き方も断る。

黙って読み飛ばすと、本人確認の段のような、確かめていない申告を紛れ込ませられる。
-}
fromRemark :: Document r -> Either String Remark
fromRemark document = do
    plain <- traverse (const (Left "付随情報に、抹消できる値がある")) document
    case plain of
        Fields fields
            | [("as", speaker), ("at", Written at), ("using", used)] <- named fields -> do
                (who, canonical) <- speakerFrom speaker
                let
                    raw = T.unpack at
                (time, checkTime) <- case canonicalTime raw of
                    Just time -> Right (time, Right True)
                    Nothing -> do
                        time <- maybe (Left "時刻を読めない") Right (iso8601ParseM raw)
                        pure (time, (at ==) <$> renderTime time)
                permissions <- fromStoredDocument used
                -- すべて復号した後に正規形を確かめる。拒否理由の順序も変えない。
                canonicalAt <- checkTime
                -- 写像と集合への復号だけでは、重複や順序の違いが消える。
                encoded <- storedDocument permissions :: Either String (Document Plain)
                unless (canonical && canonicalAt && used == encoded) (Left "付随情報の書き方が違う")
                pure (Remark who time permissions)
        _ -> Left "付随情報の欄が違う"
    where
        named fields = [(fieldNameText name, value) | (name, value) <- Map.toAscList fields]
        speakerFrom = \case
            Fields fields -> case named fields of
                [("name", Written name)] -> Right (SaidToBe name, True)
                [("actor", Written actor)] -> do
                    identifier@(Id uuid) <- maybe (Left "利用者の識別子でない") Right (parseId actor)
                    pure (RegisteredAs identifier, UUID.toText uuid == actor)
                _ -> Left "誰として書いたかを読めない"
            _ -> Left "誰として書いたかを読めない"
