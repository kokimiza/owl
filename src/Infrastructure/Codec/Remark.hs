{- | 記録の付随情報と、eyrie に渡す文書の変換（packages/eyrie/docs/design/08-owl.md 8.10）。

誰として書いたかと、いつ書いたかを置く。どちらも書いた者の申告だが、署名の対象に含まれるので、後から変えられない。
本人確認の段は置かない。使った権限から求める（"Domain.Authority.Speaker"）。
-}
module Infrastructure.Codec.Remark
    ( Remark (..)
    , toRemark
    , fromRemark
    )
where

import Control.Monad (unless)
import Data.Time.Clock (UTCTime)
import Data.Time.Format.ISO8601 (formatShowM, iso8601Format, iso8601ParseM)
import Eyrie (Document (..), Plain, fieldName, fieldNameText)

import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Data.UUID.Types qualified as UUID

import Domain.Authority.Speaker (Speaker (..))
import Domain.Shared.Id (Id (..), parseId)


data Remark = Remark {
    saidAs :: Speaker
    , saidAt :: UTCTime
    }
    deriving stock (Eq, Show)


toRemark :: Remark -> Either String (Document Plain)
toRemark remark = do
    speaker <- case saidAs remark of
        SaidToBe name -> object [("name", Written name)]
        RegisteredAs (Id actor) -> object [("actor", Written (UUID.toText actor))]
    time <- maybe (Left "時刻を書けない") (Right . T.pack) (formatShowM iso8601Format (saidAt remark))
    object [("as", speaker), ("at", Written time)]
    where
        object fields = Fields . Map.fromList <$> traverse (\(name, value) -> (,value) <$> named name) fields
        named name = maybe (Left ("欄の名前に使えない：" <> T.unpack name)) Right (fieldName name)


{- | 付随情報を読む。余分な欄も、同じ意味の別の書き方も断る。

黙って読み飛ばすと、本人確認の段のような、確かめていない申告を紛れ込ませられる。
-}
fromRemark :: Document r -> Either String Remark
fromRemark document = do
    plain <- traverse (const (Left "付随情報に、抹消できる値がある")) document
    remark <- case plain of
        Fields fields
            | [("as", speaker), ("at", Written at)] <- named fields ->
                Remark <$> speakerFrom speaker <*> maybe (Left "時刻を読めない") Right (iso8601ParseM (T.unpack at))
        _ -> Left "付随情報の欄が違う"
    again <- toRemark remark
    unless (again == plain) (Left "付随情報の書き方が違う")
    pure remark
    where
        named fields = [(fieldNameText name, value) | (name, value) <- Map.toAscList fields]
        speakerFrom = \case
            Fields fields
                | [("name", Written name)] <- named fields -> Right (SaidToBe name)
                | [("actor", Written actor)] <- named fields ->
                    maybe (Left "利用者の識別子を読めない") (Right . RegisteredAs) (parseId actor)
            _ -> Left "誰として書いたかを読めない"
