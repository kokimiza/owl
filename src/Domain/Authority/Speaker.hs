{- | 誰として書いた記録か、どこまで本人だと確かめられているか（eyrie の設計書 8.11、OWL の設計書 6.25.2、AU6）。

記録には「誰として」だけを書く。登録・サインイン・承認のどの段かは書かせず、使った権限から求める。書けない段は、偽れない。
-}
module Domain.Authority.Speaker
    ( Speaker (..)
    , speakerOf
    , strengthOf
    , claimOf
    , spokenFor
    , maySign
    )
where

import Data.Set (Set)
import Data.Text (Text)

import Data.Set qualified as Set

import Domain.Actor.Approval (ActorClaim (..), ClaimStrength (..))
import Domain.Actor.Registry (ActorId, PasskeyEvidence (..))
import Domain.Authority
import Domain.Shared.Actor (Actor (..), claimedActor)


data Speaker
    = -- | 登録していない名前。確かめようがない
      SaidToBe Text
    | RegisteredAs ActorId
    deriving stock (Eq, Ord, Show)


-- | 主体から、段を除いたもの。システムと規則は、人ではない。
speakerOf :: Actor -> Maybe Speaker
speakerOf = \case
    User (Declared name) -> Just (SaidToBe name)
    actor -> RegisteredAs <$> claimedActor actor


-- | 使った権限が示す、本人確認の段。
strengthOf :: Uses p -> Speaker -> ClaimStrength
strengthOf uses = \case
    SaidToBe _ -> DeclaredClaim
    RegisteredAs p
        | p `Set.member` approversIn uses -> ApprovedClaim
        | not (null (sessionsOf p)) -> SignedInClaim
        | otherwise -> RegisteredClaim
    where
        sessionsOf p = [s | SessionOf q d s <- used, p == q, DeviceOf d `elem` used]
        used = Set.toList (usedIn uses)


{- | 使った権限が示す主体。段は 'strengthOf' と同じ。

承認は、署名そのものを持たない。署名は記録に付いていて、読み込んだときに確かめ終えている。
-}
claimOf :: Uses p -> Speaker -> ActorClaim
claimOf uses speaker = case speaker of
    SaidToBe name -> Declared name
    RegisteredAs p -> case strengthOf uses speaker of
        ApprovedClaim | c : _ <- [c | PasskeyOf q c <- used, p == q] -> Approved p (PasskeyEvidence c "" "" "")
        SignedInClaim | s : _ <- [s | SessionOf q d s <- used, p == q, DeviceOf d `elem` used] -> SignedIn p s
        _ -> Registered p
    where
        used = Set.toList (usedIn uses)


-- | 記録が権限を使っている利用者。
spokenFor :: Uses p -> Set ActorId
spokenFor uses = authenticatedIn uses <> Set.fromList [p | PersonOf p <- Set.toList (usedIn uses)]


{- | 記録の本文に、判断した人・確かめた人として書いてよいか。人なら、記録した本人だけ。

承認の証拠は本文への署名なので、本文には書けない。サインインは、その記録が使ったものだけを書ける。
-}
maySign :: Uses p -> Speaker -> Actor -> Bool
maySign uses speaker = \case
    User (Approved _ _) -> False
    User (SignedIn p s) -> speaker == RegisteredAs p && or [True | SessionOf q _ t <- used, p == q, s == t]
    User (Registered p) -> speaker == RegisteredAs p
    User (Declared name) -> speaker == SaidToBe name
    System _ -> True
    Rule _ _ -> True
    where
        used = Set.toList (usedIn uses)
