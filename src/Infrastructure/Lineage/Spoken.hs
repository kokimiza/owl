{- | 一つの記録に並べて書くもの（packages/eyrie/docs/design/08-owl.md 8.10・8.11）。

権限の操作、帳簿のイベント、値の抹消の宣言の順に並べる。操作とイベントが合うことは "Domain.Authority.Recorded" が、宣言と
イベントが合うことは "Infrastructure.Lineage.Application" が確かめる。
-}
module Infrastructure.Lineage.Spoken
    ( Who
    , principalOf
    , whoIs
    , Grant (..)
    , permitted
    , keyIn
    , Spoken (..)
    , toSpoken
    , fromSpoken
    , controlIn
    , erasedBy
    )
where

import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (listToMaybe)
import Data.Set (Set)
import Data.Text (Text)
import Eyrie
import GHC.Generics (Generic)

import Data.Set qualified as Set

import Domain.Authority (Permission)
import Domain.Authority.Carried (Carried (..))
import Domain.Authority.Key
import Domain.Book.Step.Standpoint (Enrolled)
import Domain.Event (DomainEvent)
import Infrastructure.Codec.Document

import Domain.Authority qualified as Owl
import Domain.Book.Step.Standpoint qualified as Owl


-- | 登録した主体の名前。
type Who = Enrolled CommitId


principalOf :: Who -> Principal
principalOf (Owl.Enrolled i at) = Principal i at


whoIs :: Principal -> Who
whoIs (Principal i at) = Owl.Enrolled i at


{- | 登録が与えるもの。公開鍵も、その鍵で確かめられることとして、権限と一緒に持たせる。登録した鍵は、eyrie が、書いた時点の
権限の状態の中で渡すので、祖先だけから決まる（FR-EYR-147）。
-}
data Grant = May Permission | VerifiedBy VerifyingKey
    deriving stock (Eq, Generic, Ord, Show)


permitted :: Set Grant -> Set Permission
permitted granted = Set.fromDistinctAscList [permission | May permission <- Set.toAscList granted]


keyIn :: Set Grant -> Maybe VerifyingKey
keyIn granted = listToMaybe [key | VerifiedBy key <- Set.toAscList granted]


data Spoken
    = Carrying (Carried Who)
    | Stated DomainEvent
    | -- | 値の抹消。帳簿のイベントは記録を短い識別子で指すので、消す値そのものは、ここで指す
      Erasing (NonEmpty ValueRef)
    deriving stock (Eq, Generic, Show)


toSpoken :: Spoken -> Either String (Typed Plain)
toSpoken = \case
    Carrying carried -> storedDocument carried >>= typedAs carrying
    Stated event -> toDocument event
    Erasing refs -> typedAs erasing (List (valueRefDocument <$> toList refs))


-- | 抹消できる値は、中身ではなく目印で読む。中身に頼る判断を作れない。
fromSpoken :: Typed ValueRef -> Either String Spoken
fromSpoken typed@(Typed name _ contents)
    | name `notElem` [carrying, erasing] = Stated <$> fromDocument (Right . markOf) typed
    | not (isCurrent typed) = Left "知らない版"
    | name == carrying = Carrying <$> fromStoredDocument contents
    | otherwise = case contents of
        List (one : others) -> maybe (Left "抹消する値を読めない") (Right . Erasing) (traverse readValueRef (one :| others))
        _ -> Left "抹消する値がない"


carrying, erasing :: Text
carrying = "Authority"
erasing = "Erasure"


controlIn :: Spoken -> Maybe (Control Grant)
controlIn = \case
    Carrying (Carried change key) -> case change of
        Owl.Enrolling permissions before proof ->
            Just (Enrol (Enrolment (granting permissions key) (principalOf <$> before) (proving proof)))
        Owl.EnrollingSuccessor permissions -> Just (EnrolForOneUse (granting permissions key))
        Owl.Revoking who -> Just (Revoke (principalOf who))
        Owl.Withdrawing who permissions -> Just (Withdraw (principalOf who) (Set.mapMonotonic May permissions))
        Owl.HandingKey name to -> (`Entrust` Set.map recipient to) <$> keyName (recordKeyNameBytes name)
    _ -> Nothing
    where
        granting permissions key = Set.mapMonotonic May permissions <> foldMap (Set.singleton . VerifiedBy) key
        proving = \case
            Owl.Keyless -> NoProof
            Owl.SignsWhenUsed -> ItsSignature
            Owl.SignsFromEnrolment -> ItsSignatureThroughout
        recipient = \case
            Owl.Already who -> Enrolled (principalOf who)
            Owl.EnrolledAlong at -> EnrolledHere at


erasedBy :: Spoken -> Set ValueRef
erasedBy = \case
    Erasing refs -> foldMap Set.singleton refs
    _ -> Set.empty
