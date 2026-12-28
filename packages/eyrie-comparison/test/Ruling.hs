-- | OWL の権限の規則（"Domain.Authority"）を、eyrie に渡せる形にする。載せ替えでは、基盤層がこの形でつなぐ。
module Ruling (ruled, ruledBy, standingFrom) where

import Data.Set (Set)
import Domain.Authority (Permission)
import Domain.Authority.Key (mkRecordKeyName)
import Eyrie

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Domain.Authority qualified as Owl


ruled :: MayControl Permission
ruled = ruledBy id


-- | 別の言葉で書いた権限を、OWL の権限に直してから判断する。
ruledBy :: Ord permission => (Set permission -> Set Permission) -> MayControl permission
ruledBy translated authority signed = any allowed . asked
    where
        allowed = Owl.mayChange standing (translated <$> relies signed)
        standing = standingFrom translated authority
        asked = \case
            Enrol e -> Just (Owl.Enrolling (translated (grants e)) (succeeds e) (proving (proof e)))
            EnrolForOneUse granted -> Just (Owl.EnrollingSuccessor (translated granted))
            Revoke p -> Just (Owl.Revoking p)
            Withdraw p taken -> Just (Owl.Withdrawing p (translated taken))
            Entrust key to -> (`Owl.HandingKey` Set.map recipient to) <$> mkRecordKeyName (keyNameBytes key)
        recipient = \case
            Enrolled p -> Owl.Already p
            EnrolledHere at -> Owl.EnrolledAlong at
        proving = \case
            NoProof -> Owl.Keyless
            ItsSignature -> Owl.SignsWhenUsed
            ItsSignatureThroughout -> Owl.SignsFromEnrolment


{- | 採用されていない登録の主体は、有効なものにも、これまでの登録にも入れない。'lingeringPrincipals' で別に渡す。採否が
決まる前に呼ばれる 'mayControl' では、まだ分からないので、すべて入る。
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
