{- | 記録の鍵の更新（packages/eyrie/docs/design/11-owl-interplay.md 11.1）。

二台が並行して別々の端末を失効させると、どちらの新しい鍵も、もう一方が失効させた端末に渡っている。使える鍵が残らないので、
分かれた記録を合わせることもできない。片方の系列で残りの端末も失効させ、両方を除いた相手に、新しい鍵を渡し直す。
-}
module Domain.Book.Step.Renewal (nextDataKey, revocations, renewalFor) where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict (Map)
import Data.Set (Set)
import Data.Word (Word32)

import Data.List.NonEmpty qualified as NE
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Domain.Book.Step.Directory
import Domain.Event (DomainEvent (..))
import Domain.Membership (MembershipEvent (..), PeerId)
import Domain.Shared.Id (Id, Kind (KTx))
import Domain.Shared.Reason (Reason)


-- | 次の版。書く者が知っている更新から数える。
nextDataKey :: (c -> Bool) -> Directory c -> Word32
nextDataKey isKnownHere directory =
    1
        + maximum (1 : [v | MembershipEvent (DataKeyRotated v) <- notedOn isKnownHere DataKeyPage directory])


-- | 端末の失効と、そのときの理由と最後に信頼できる時点。
revocations :: Directory c -> Map PeerId (Reason, Maybe (Id 'KTx))
revocations directory =
    Map.fromList
        [ (d, (why, trusted))
        | MembershipEvent (PeerRevoked d why trusted) <- deviceEvents (const True) directory
        ]


{- | 使える鍵を作り直す記録。@gone@ は、ほかの系列で失効したのに、書く先端ではまだ有効な端末。理由は、失効させた者が書いた
ものを使う。理由の分からない端末があれば、作らない。
-}
renewalFor :: (c -> Bool) -> Directory c -> Set PeerId -> Maybe (NonEmpty DomainEvent)
renewalFor isKnownHere directory gone
    | Map.size reasons == Set.size gone =
        Just
            ( foldr
                NE.cons
                (rotating :| [])
                [MembershipEvent (PeerRevoked d why trusted) | (d, (why, trusted)) <- Map.toList reasons]
            )
    | otherwise = Nothing
    where
        reasons = Map.restrictKeys (revocations directory) gone
        rotating = MembershipEvent (DataKeyRotated (nextDataKey isKnownHere directory))
