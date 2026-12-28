-- | OWL の権限の規則（"Domain.Authority"）を、eyrie に渡せる形にする。載せ替えでは、基盤層がこの形でつなぐ。
module Ruling (ruled, ruledBy) where

import Data.Set (Set)
import Domain.Authority (Permission)
import Eyrie

import Domain.Authority qualified as Owl


ruled :: MayControl Permission
ruled = ruledBy id


-- | 別の言葉で書いた権限を、OWL の権限に直してから判断する。
ruledBy :: Ord permission => (Set permission -> Set Permission) -> MayControl permission
ruledBy translated authority signed control =
    Owl.mayChange
        Owl.Standing {
            Owl.active = translated <$> activePrincipals authority
            , Owl.enrolled = translated . grants <$> everyEnrolment authority
            }
        (translated <$> relies signed)
        case control of
            Enrol e -> Owl.Enrolling (translated (grants e)) (succeeds e) (asked (proof e))
            EnrolForOneUse granted -> Owl.EnrollingSuccessor (translated granted)
            Revoke p -> Owl.Revoking p
            Withdraw p taken -> Owl.Withdrawing p (translated taken)
            Entrust _ _ -> Owl.HandingKey
    where
        asked = \case
            NoProof -> Owl.Keyless
            ItsSignature -> Owl.SignsWhenUsed
            ItsSignatureThroughout -> Owl.SignsFromEnrolment
