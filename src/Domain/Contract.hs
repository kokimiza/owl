{- | 契約台帳（設計書 6.26, FR-CTR-*）。

家賃・サブスクリプション・保険・借入・リースなど、期間を持ち更新や解約の
期限がある契約そのものを記録する。定期取引（6.24.3、支払いの発生）とは別の
概念で、こちらは「何を・誰と・いつまで・どう更新するか」を持つ。
個人事業者でも法人でも同じ形で使える（事業者の種類に依存しない）。

'Contract' と 'ContractState' の構成子は公開しない。状態を変えられるのは
'decide' が検証して返した 'ContractEvent' を 'applyEvent' することだけである。
-}
module Domain.Contract
    ( ContractId
    , ContractKind (..)
    , BillingCycle (..)
    , cycleMonths
    , PaymentTerms (..)
    , regularPayment
    , RenewalTerms (..)
    , ContractInput (..)
    , Contract
    , contractId
    , contractContent
    , contractEvidence
    , terminatedOn
    , contractTerms
    , contractSettlements
    , contractApportionments
    , nextApportionmentNumber
    , AgreedTerms (..)
    , RecordedAmendment (..)
    , contractSchedule
    , agreedSchedule
    , paymentsAwaitingSchedule
    , nextScheduleNumber
    , copyInterestConvention
    , isActiveOn
    , noticeDeadline
    , paymentDaysBetween
    , ContractState
    , emptyContracts
    , findContract
    , findAllContracts
    , findLookAlikeContracts
    , ContractContext (..)
    , BasisInput (..)
    , effectiveSettlements
    , ContractCommand (..)
    , ContractEvent (..)
    , ContractError (..)
    , decide
    , applyEvent
    )
where

import Data.Data (Data)
import Data.List.NonEmpty (NonEmpty)
import Data.Time.Calendar (Day)
import GHC.Generics (Generic)

import Domain.Contract.Agreement
import Domain.Contract.Apportionment
import Domain.Contract.ApportionmentService
import Domain.Contract.Content
import Domain.Contract.Context
import Domain.Contract.CounterpartySchedule
import Domain.Contract.Lifecycle
import Domain.Contract.Matching
import Domain.Contract.Record
import Domain.Contract.Schedule
import Domain.Contract.Settlement
import Domain.Contract.State
import Domain.Contract.TermsService
import Domain.Evidence (EvidenceId)
import Domain.Shared.Id
import Domain.Shared.Money (Money (..))
import Domain.Shared.Reason (Reason)


data ContractCommand
    = RegisterContract ContractId ContractInput
    | ChangeContract ContractId ContractInput Reason
    | TerminateContract ContractId Day Reason
    | LinkContractEvidence ContractId EvidenceId Reason
    | UnlinkContractEvidence ContractId EvidenceId Reason
    | AgreeTerms ContractId FinancingTerms
    | AmendTerms ContractId Day TermsChange Reason
    | RecordPrepayment ContractId Day Prepayment Reason
    | -- | 内訳を省けば、残っている利息と元本にちょうど同じ額の明細を当てる
      AssignSettlement ContractId LineKey (Id 'KJournal) (Maybe (NonEmpty SettlementPart)) BasisInput
    | WithdrawSettlement ContractId LineKey (Id 'KJournal) Reason
    | StateCounterpartySchedule ContractId CounterpartySchedule
    | WithdrawCounterpartySchedule ContractId Int Reason
    | ApportionAmount ContractId ApportionmentTerms
    | -- | 契約・番号・サービスを受けなくなった最初の日・返された額
      EndApportionment ContractId Int Day Money Reason
    | RetractApportionment ContractId Int Reason
    deriving stock (Data, Eq, Generic, Show)


decide
    :: ContractContext -> ContractCommand -> ContractState -> Either [ContractError] [ContractEvent]
decide context command state = fmap pure case command of
    RegisterContract i input -> registerContract context i input state
    ChangeContract i input r -> changeContract context i input r state
    TerminateContract i day r -> terminateContract i day r state
    LinkContractEvidence i evidence r -> linkContractEvidence context i evidence r state
    UnlinkContractEvidence i evidence r -> unlinkContractEvidence i evidence r state
    AgreeTerms i terms -> agreeTerms context i terms state
    AmendTerms i day changed r -> amendTerms context i day changed r state
    RecordPrepayment i day prepayment r -> recordPrepayment context i day prepayment r state
    AssignSettlement i key entry parts basis -> assignSettlement context i key entry parts basis state
    WithdrawSettlement i key entry r -> withdrawSettlement i key entry r state
    StateCounterpartySchedule i schedule -> stateCounterpartySchedule context i schedule state
    WithdrawCounterpartySchedule i n r -> withdrawCounterpartySchedule i n r state
    ApportionAmount i terms -> apportionAmount i terms state
    EndApportionment i n on refund r -> endContractApportionment i n on refund r state
    RetractApportionment i n r -> cancelApportionment i n r state
