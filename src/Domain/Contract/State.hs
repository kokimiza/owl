-- | 契約の集約の状態・イベントと、その中の検索。
module Domain.Contract.State
    ( ContractState (..)
    , emptyContracts
    , findContract
    , findAllContracts
    , findLookAlikeContracts
    , ContractEvent (..)
    , settlementsBy
    , applyEvent
    )
where

import Data.Data (Data)
import Data.Map.Strict (Map)
import Data.Maybe (isNothing)
import Data.Time.Calendar (Day)
import GHC.Generics (Generic)

import Data.Map.Strict qualified as Map

import Domain.Contract.Agreement
import Domain.Contract.Apportionment
import Domain.Contract.Content
import Domain.Contract.CounterpartySchedule
import Domain.Contract.Record
import Domain.Contract.Schedule
import Domain.Contract.Settlement
import Domain.Evidence (EvidenceId)
import Domain.Shared.Id
import Domain.Shared.Money (Money (..))
import Domain.Shared.Reason (Reason)


newtype ContractState = ContractState (Map ContractId Contract)
    deriving stock (Data, Eq, Generic, Show)


emptyContracts :: ContractState
emptyContracts = ContractState Map.empty


findContract :: ContractId -> ContractState -> Maybe Contract
findContract i (ContractState m) = Map.lookup i m


findAllContracts :: ContractState -> [Contract]
findAllContracts (ContractState m) = Map.elems m


{- | 同じ契約を二度登録したかもしれない、解約していない契約（CHK-CTR-01）。相手・種類・開始日が同じものを、それぞれまとめる。
同じ相手と同じ日に別々の契約を結ぶこともあるので、機械ではまとめない。相手を登録していない契約は、見分けられないので挙げない。
-}
findLookAlikeContracts :: ContractState -> [[ContractId]]
findLookAlikeContracts state = filter ((> 1) . length) (Map.elems alike)
    where
        alike =
            Map.fromListWith
                (flip (<>))
                [ ((party, contractKind content, contractStartsOn content), [contractId c])
                | c <- findAllContracts state
                , isNothing (terminatedOn c)
                , let
                    content = contractContent c
                , Just party <- [contractCounterparty content]
                ]


data ContractEvent
    = ContractRegistered ContractId ContractInput
    | ContractChanged ContractId ContractInput Reason
    | ContractTerminated ContractId Day Reason
    | ContractEvidenceLinked ContractId EvidenceId Reason
    | ContractEvidenceUnlinked ContractId EvidenceId Reason
    | ContractTermsAgreed ContractId FinancingTerms
    | ContractTermsAmended ContractId Day TermsChange Reason
    | PrepaymentAgreed ContractId Day Prepayment Reason
    | SettlementAssigned ContractId Settlement
    | SettlementWithdrawn ContractId LineKey (Id 'KJournal) Reason
    | CounterpartyScheduleStated ContractId Int CounterpartySchedule
    | CounterpartyScheduleWithdrawn ContractId Int Reason
    | AmountApportioned ContractId Int ApportionmentTerms
    | ApportionmentEnded ContractId Int Day Money Reason
    | ApportionmentCancelled ContractId Int Reason
    deriving stock (Data, Eq, Generic, Show)


-- | その仕訳を使う対応付け（契約を問わない）。
settlementsBy :: Id 'KJournal -> ContractState -> [Settlement]
settlementsBy entry state =
    [s | c <- findAllContracts state, s <- contractSettlements c, settledBy s == entry]


-- | 検証済みのイベントを反映する。検証はしない（設計書 4.3 規則1）。
applyEvent :: ContractState -> ContractEvent -> ContractState
applyEvent (ContractState m) = \case
    ContractRegistered i input -> ContractState (Map.insert i (Contract i input [] Nothing Nothing [] []) m)
    ContractChanged i input _ -> ContractState (Map.adjust (\c -> c {contractContent = input}) i m)
    ContractTerminated i day _ -> ContractState (Map.adjust (\c -> c {terminatedOn = Just day}) i m)
    ContractEvidenceLinked i evidence _ ->
        ContractState (Map.adjust (\c -> c {contractEvidence = contractEvidence c <> [evidence]}) i m)
    ContractEvidenceUnlinked i evidence _ ->
        ContractState
            (Map.adjust (\c -> c {contractEvidence = filter (/= evidence) (contractEvidence c)}) i m)
    ContractTermsAgreed i terms ->
        ContractState (Map.adjust (\c -> c {contractTerms = Just (AgreedTerms terms [] [])}) i m)
    ContractTermsAmended i day changed r -> amendedWith i (RecordedAmendment (TermsAmended day changed) r)
    PrepaymentAgreed i day prepayment r -> amendedWith i (RecordedAmendment (PrincipalPrepaid day prepayment) r)
    SettlementAssigned i settlement ->
        ContractState
            (Map.adjust (\c -> c {contractSettlements = contractSettlements c <> [settlement]}) i m)
    SettlementWithdrawn i key entry _ ->
        ContractState
            ( Map.adjust
                ( \c ->
                    c {
                        contractSettlements =
                            filter (\s -> (settledLine s, settledBy s) /= (key, entry)) (contractSettlements c)
                        }
                )
                i
                m
            )
    CounterpartyScheduleStated i n schedule ->
        onTerms i \agreed ->
            agreed {
                counterpartySchedules =
                    counterpartySchedules agreed
                        <> [RecordedSchedule n schedule (length (agreedAmendments agreed)) Nothing]
                }
    CounterpartyScheduleWithdrawn i n r ->
        onTerms i \agreed ->
            agreed {
                counterpartySchedules =
                    [ if recordedNumber s == n then s {withdrawnFor = Just r} else s
                    | s <- counterpartySchedules agreed
                    ]
                }
    AmountApportioned i n terms ->
        ContractState
            ( Map.adjust
                (\c -> c {contractApportionments = contractApportionments c <> [Apportionment n terms Apportioning]})
                i
                m
            )
    ApportionmentEnded i n on refund r -> standing i n (EndedEarly on refund r)
    ApportionmentCancelled i n r -> standing i n (ApportionmentRetracted r)
    where
        standing i n status =
            ContractState
                ( Map.adjust
                    ( \c ->
                        c {
                            contractApportionments =
                                [ if apportionmentNumber a == n then a {apportionmentStatus = status} else a
                                | a <- contractApportionments c
                                ]
                            }
                    )
                    i
                    m
                )
        onTerms i change = ContractState (Map.adjust (\c -> c {contractTerms = change <$> contractTerms c}) i m)
        amendedWith i recorded = onTerms i (append recorded)
        append recorded agreed = agreed {agreedAmendments = agreedAmendments agreed <> [recorded]}
