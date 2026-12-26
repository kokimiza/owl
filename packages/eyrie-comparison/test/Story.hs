-- | OWL と eyrie の両方に直せる、端末と利用者の操作の列。
module Story
    ( Device
    , Person
    , Key
    , Session
    , Claim (..)
    , Act (..)
    , Deed (..)
    , Story
    , ancestry
    , before
    )
where

import Data.Map.Strict (Map)
import Data.Set (Set)
import Domain.Actor.Registry (ActorRole, ApprovalPolicy)
import Domain.Membership (MemberRole)

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set


type Device = Int


type Person = Int


type Key = Int


type Session = Int


-- | 記録の主体。
data Claim
    = Nameless
    | Named Person
    | InSession Person Session
    | ApprovedWith Person Key
    deriving stock (Eq, Show)


data Act
    = -- | 帳簿・組織・最初の Owner の端末 0 を作る
      Found
    | -- | ほかの記録に触れない記帳
      Enter
    | AddDevice Device MemberRole
    | ChangeRole Device MemberRole
    | RevokeDevice Device
    | -- | 復旧コードによる復旧と、同時に行うパスキーの初期化
      Recover Device (Maybe (Person, Key))
    | Register Person ActorRole
    | ChangePersonRole Person ActorRole
    | Retire Person
    | AddKey Person Key
    | RevokeKey Person Key
    | SetPolicy ApprovalPolicy
    | SignIn Person Key Session
    | SignOut Session
    | -- | 判断を含まない統合
      Unite
    | -- | この先端の系列だけを残す解決
      Keep Int
    deriving stock (Eq, Show)


data Deed = Deed {
    number :: Int
    , after :: [Int]
    , by :: Device
    , claim :: Claim
    , act :: Act
    }
    deriving stock (Eq, Show)


-- | 親が先の順。
type Story = [Deed]


-- | 番号ごとの、自分を含む祖先。
ancestry :: Story -> Map Int (Set Int)
ancestry = foldl' add Map.empty
    where
        add known d =
            Map.insert
                (number d)
                (Set.insert (number d) (foldMap (\p -> Map.findWithDefault Set.empty p known) (after d)))
                known


-- | 自分を含まない祖先。
before :: Map Int (Set Int) -> Deed -> Set Int
before known d = Set.delete (number d) (Map.findWithDefault Set.empty (number d) known)
