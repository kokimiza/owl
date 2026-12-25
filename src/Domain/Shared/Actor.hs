{- | 判断・記録の主体（設計書 5.4・6.25.2）。

利用者は 'ActorClaim' で表し、本人確認の段（名乗り・登録・サインイン・承認）を区別する。
下の段を上の段として扱わない（AU6）。
-}
module Domain.Shared.Actor
    ( Actor (..)
    , ActorError (..)
    , mkUser
    , declaredUser
    , actorNameText
    , claimedActor
    , signedOut
    )
where

import Data.Data (Data)
import Data.Text (Text)
import GHC.Generics (Generic)

import Data.Text qualified as T
import Data.UUID.Types qualified as UUID

import Domain.Actor.Approval (ActorClaim (..))
import Domain.Actor.Registry (ActorId)
import Domain.Actor.Subject (withoutSession)
import Domain.Shared.Id (Id (..))


data Actor
    = User ActorClaim
    | -- | システムの処理（例：取込、減価償却の計算）
      System Text
    | -- | 判断規則とその版（P1）
      Rule Text Int
    deriving stock (Data, Eq, Generic, Ord, Show)


data ActorError = EmptyActorName
    deriving stock (Data, Eq, Generic, Show)


-- | 名乗りの利用者（本人確認なし）。
declaredUser :: Text -> Actor
declaredUser = User . Declared


mkUser :: Text -> Either ActorError Actor
mkUser raw
    | T.null name = Left EmptyActorName
    | otherwise = Right (declaredUser name)
    where
        name = T.strip raw


{- | 主体の名前の文字列。登録した利用者は表示名ではなく Actor ID を出す
（表示名は登録簿から引く。ここでは名乗りと取り違えない）。
-}
actorNameText :: Actor -> Text
actorNameText = \case
    User (Declared name) -> name
    User (Registered (Id uuid)) -> UUID.toText uuid
    User (SignedIn (Id uuid) _) -> UUID.toText uuid
    User (Approved (Id uuid) _) -> UUID.toText uuid
    System name -> name
    Rule name _ -> name


-- | 登録した利用者としての主体なら、その利用者。名乗り・システム・規則は 'Nothing'。
claimedActor :: Actor -> Maybe ActorId
claimedActor = \case
    User (Registered actor) -> Just actor
    User (SignedIn actor _) -> Just actor
    User (Approved actor _) -> Just actor
    _ -> Nothing


-- | サインインが終わった後の主体（'withoutSession'）。
signedOut :: Actor -> Actor
signedOut = \case
    User claim -> User (withoutSession claim)
    other -> other
