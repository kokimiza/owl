-- | 契約の判断の文脈と失敗。
module Domain.Contract.Context
    ( ContractContext (..)
    , ContractError (..)
    , validateInput
    , requireContract
    , requireTerms
    , validateDerivable
    )
where

import Data.Data (Data)
import Data.Foldable (traverse_)
import Data.List.NonEmpty (NonEmpty)
import Data.Time.Calendar (Day)
import GHC.Generics (Generic)

import Domain.Contract.Agreement
import Domain.Contract.Apportionment
import Domain.Contract.Content
import Domain.Contract.CounterpartySchedule
import Domain.Contract.Record
import Domain.Contract.Schedule
import Domain.Contract.Settlement
import Domain.Contract.State
import Domain.Evidence (EvidenceId)
import Domain.LegalRule.Ref (LegalRuleRef)
import Domain.Master.Counterparty (CounterpartyId)
import Domain.Shared.Id
import Domain.Shared.Money (Money (..))
import Domain.Shared.Occasion (Occasion)
import Domain.Shared.Text (isBlank)
import Domain.Shared.Validation (Validation, check, ok)


-- | 他の集約を読む判断に必要な文脈。
data ContractContext = ContractContext {
    counterpartyExists :: CounterpartyId -> Bool
    , evidenceExists :: EvidenceId -> Bool
    , businessCalendar :: BusinessCalendar
    , settlingJournal :: Id 'KJournal -> Maybe SettlingJournal
    , statutoryOrder :: Day -> Maybe (LegalRuleRef, NonEmpty SettlementPurpose)
    -- ^ その日の支払いに使う、法令の充当の順序（帳簿が採用した規則）
    , contractOccasion :: Occasion
    , hasSeenContent :: ContractId -> Bool
    -- ^ 契約の今の内容を、書いた人が知っていたか。記録するときは、いつも知っている
    , hasSeenTerms :: ContractId -> Bool
    -- ^ 返済の今の条件と相手方の予定表を、書いた人が知っていたか
    , hasSeenSettlement :: ContractId -> LineKey -> Id 'KJournal -> Bool
    }


data ContractError
    = DuplicateContractId ContractId
    | ContractNotFound ContractId
    | BlankContractTitle
    | ContractCounterpartyNotFound CounterpartyId
    | InvalidContractDates
    | InvalidNoticeDays
    | InvalidRenewalMonths
    | InvalidPaymentTerms
    | ContractAlreadyTerminated ContractId
    | ContractEvidenceNotFound EvidenceId
    | ContractEvidenceAlreadyLinked ContractId EvidenceId
    | ContractEvidenceNotLinked ContractId EvidenceId
    | TermsAlreadyAgreed ContractId
    | TermsNotAgreed ContractId
    | -- | 定額の支払条件と返済の条件は同時に持てない
      PaymentStatedTwice ContractId
    | ConventionFromAnotherCounterparty ContractId
    | TermsRejected ScheduleError
    | SettlementRejected SettlementError
    | ApportionmentRejected ApportionmentError
    | CounterpartyScheduleRejected CounterpartyScheduleError
    deriving stock (Data, Eq, Generic, Show)


validateInput :: ContractContext -> ContractInput -> Validation [ContractError] ()
validateInput context input =
    check (not (isBlank (contractTitle input))) BlankContractTitle
        *> check
            (maybe True (contractStartsOn input <=) (contractEndsOn input))
            InvalidContractDates
        *> check (contractNoticeDays input >= 0) InvalidNoticeDays
        *> check renewalOk InvalidRenewalMonths
        *> check paymentOk InvalidPaymentTerms
        *> counterpartyOk
    where
        renewalOk = case contractRenewal input of
            AutoRenewal months -> months > 0
            _ -> True
        paymentOk = case contractPayment input of
            Nothing -> True
            Just terms ->
                cycleMonths (paymentCycle terms) > 0
                    && minor (paymentAmount terms) > 0
                    && contractStartsOn input <= firstPaymentOn terms
        counterpartyOk = case contractCounterparty input of
            Nothing -> check True BlankContractTitle
            Just cp -> check (counterpartyExists context cp) (ContractCounterpartyNotFound cp)


requireContract :: ContractId -> ContractState -> Either [ContractError] Contract
requireContract i state = maybe (Left [ContractNotFound i]) Right (findContract i state)


-- | 返済の条件を合意した契約の、その条件。
requireTerms :: ContractId -> ContractState -> Either [ContractError] (Contract, AgreedTerms)
requireTerms i state = do
    c <- requireContract i state
    maybe (Left [TermsNotAgreed i]) (Right . (c,)) (contractTerms c)


-- | 記録できるのは、予定表を最後まで計算できる条件だけ（PS4）。
validateDerivable
    :: ContractContext -> FinancingTerms -> [Amendment] -> Validation [ContractError] ()
validateDerivable context terms amendments =
    either
        (traverse_ (check False . TermsRejected))
        (const (ok ()))
        (deriveSchedule (businessCalendar context) terms amendments)
