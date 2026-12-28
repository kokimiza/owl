-- | OWL の権限の規則（"Domain.Authority"）を、eyrie に渡せる形にする。
module Infrastructure.Lineage.Ruling (ruled, ruledBy, endorsedBy, standingFrom) where

import Data.Set (Set)
import Eyrie

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Domain.Authority (Permission)
import Domain.Authority.Endorsement (mayEndorse, mayEndorseEnrolment, needsOwnerToEndorse)
import Domain.Authority.Key (mkRecordKeyName)

import Domain.Authority qualified as Owl
import Domain.Authority.Endorsement qualified as Owl (mayResolve)


ruled :: Powers Permission
ruled = endorsedBy id (ruledBy id)


-- | 解決と裏書きの権限を合わせる。
endorsedBy :: (Set permission -> Set Permission) -> MayControl permission -> Powers permission
endorsedBy translated controlling =
    Powers {
        mayControl = controlling
        , mayResolve = \_ -> Owl.mayResolve . usesOf
        , endorsing = \_ signed ->
            let
                uses = usesOf signed
            in
                if mayEndorseEnrolment uses then ForEnrolments else if mayEndorse uses then ForRecords else NoWord
        , isWeighty = \case
            Enrol e -> needsOwnerToEndorse (enrollingIn translated e)
            EnrolForOneUse granted -> needsOwnerToEndorse (Owl.EnrollingSuccessor (translated granted) :: Owl.Change Principal)
            _ -> False
        }
    where
        usesOf signed = translated <$> relies signed


enrollingIn :: (Set permission -> Set Permission) -> Enrolment permission -> Owl.Change Principal
enrollingIn translated e = Owl.Enrolling (translated (grants e)) (succeeds e) (proving (proof e))
    where
        proving = \case
            NoProof -> Owl.Keyless
            ItsSignature -> Owl.SignsWhenUsed
            ItsSignatureThroughout -> Owl.SignsFromEnrolment


-- | 別の言葉で書いた権限を、OWL の権限に直してから判断する。
ruledBy :: Ord permission => (Set permission -> Set Permission) -> MayControl permission
ruledBy translated authority signed = any allowed . asked
    where
        allowed = \case
            Owl.Revoking p | Map.member p refused -> Owl.mayStopLingering refused standing uses p
            change -> Owl.mayChange standing uses change
        uses = translated <$> relies signed
        refused = translated <$> lingeringPrincipals authority
        standing = standingFrom translated authority
        asked = \case
            Enrol e -> Just (enrollingIn translated e)
            EnrolForOneUse granted -> Just (Owl.EnrollingSuccessor (translated granted))
            Revoke p -> Just (Owl.Revoking p)
            Withdraw p taken -> Just (Owl.Withdrawing p (translated taken))
            Entrust key to -> (`Owl.HandingKey` Set.map recipient to) <$> mkRecordKeyName (keyNameBytes key)
        recipient = \case
            Enrolled p -> Owl.Already p
            EnrolledHere at -> Owl.EnrolledAlong at


{- | 採用されていない登録の主体は、有効なものにも、これまでの登録にも入れない。'lingeringPrincipals' で別に渡す。eyrie は
採否を求めた後にやり直すので、'mayControl' が最後に見る様子でも、同じように除いてある（FR-EYR-146）。
-}
standingFrom
    :: Ord permission
    => (Set permission -> Set Permission) -> Authority permission -> Owl.Standing Principal
standingFrom translated authority =
    Owl.Standing {
        Owl.active = translated <$> activePrincipals authority
        , Owl.enrolled =
            translated . grants <$> Map.filterWithKey (\p _ -> isFounded p authority) (everyEnrolment authority)
        }
