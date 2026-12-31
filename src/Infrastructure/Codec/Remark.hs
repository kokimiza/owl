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

import Control.Monad (unless)
import Data.Map.Strict (Map)
import Data.Set (Set)
import Data.Time.Clock (UTCTime)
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
                time <- maybe (Left "時刻を読めない") Right (iso8601ParseM (T.unpack at))
                permissions <- fromStoredDocument used
                -- すべて復号した後に正規形を確かめる。拒否理由の順序も変えない。
                rendered <- renderTime time
                -- 写像と集合への復号だけでは、重複や順序の違いが消える。
                encoded <- storedDocument permissions :: Either String (Document Plain)
                unless (canonical && at == rendered && used == encoded) (Left "付随情報の書き方が違う")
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
