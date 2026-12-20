{- | プレゼンター：契約台帳の一覧（設計書 6.26, FR-CTR-001）。

財務担当者が読める形で、題名・種類・取引先・期間・更新条件・申出期限・
支払条件・契約書の証憑の件数・状態を示す。内部モデルはそのまま出さない。
-}
module Interface.Presenter.Contract.List
    ( presentContracts
    , presentContractRow
    , contractKindText
    , contractStateText
    )
where

import Data.Text (Text)
import Data.Time.Calendar (Day)

import Data.Text qualified as T

import Application.Port.Resolve.Reference (displayContractIn)
import Domain.Book.State (BookState, bookContracts)
import Domain.Contract
    ( BillingCycle
    , Contract
    , ContractInput (..)
    , ContractKind (..)
    , PaymentTerms (..)
    , RenewalTerms (..)
    , contractContent
    , contractId
    , cycleMonths
    , isActiveOn
    , noticeDeadline
    , terminatedOn
    )
import Domain.Shared.Money (minor)
import Interface.Catalog.Contract.List
import Interface.Catalog.Journal.JournalList (groupDigits)
import Interface.Catalog.Language (Language)
import Query.ContractView (ContractRow (..), contractView)


presentContracts :: Language -> Day -> BookState -> [Text]
presentContracts lang today state = case contractView state of
    [] -> [emptyText lang]
    rows -> headingText lang (length rows) : concatMap (presentContractRow lang today state) rows


presentContractRow :: Language -> Day -> BookState -> ContractRow -> [Text]
presentContractRow lang today state row =
    [ lineText
        lang
        (displayContractIn (bookContracts state) (contractId contract))
        (contractTitle content)
        (contractKindText lang (contractKind content))
        (maybe (noCounterpartyText lang) id (rowCounterpartyName row))
        period
        (contractStateText lang today contract)
    , detailText
        lang
        renewal
        notice
        payment
        (evidenceCountText lang (rowEvidenceCount row))
        (maybe T.empty (noteText lang) (contractNote content))
    ]
    where
        contract = rowContract row
        content = contractContent contract
        period = case contractEndsOn content of
            Nothing -> openEndedText lang (T.show (contractStartsOn content))
            Just end -> periodText lang (T.show (contractStartsOn content)) (T.show end)
        renewal = case contractRenewal content of
            NoRenewal -> renewalNoneText lang
            ManualRenewal -> renewalManualText lang
            AutoRenewal months -> renewalAutoText lang months
        notice = case noticeDeadline contract of
            Nothing -> noticeNoneText lang
            Just due -> noticeText lang (T.show due) (contractNoticeDays content)
        payment = case contractPayment content of
            Nothing -> paymentNoneText lang
            Just terms ->
                paymentText
                    lang
                    (groupDigits (minor (paymentAmount terms)))
                    (cycleText (cycleMonths (paymentCycle terms)))
                    (T.show (firstPaymentOn terms))
        cycleText 1 = cycleMonthlyText lang
        cycleText months = cycleMonthsText lang months


contractKindText :: Language -> ContractKind -> Text
contractKindText lang = \case
    LeaseContract -> kindLeaseText lang
    SubscriptionContract -> kindSubscriptionText lang
    InsuranceContract -> kindInsuranceText lang
    LoanContract -> kindLoanText lang
    ServiceContract -> kindServiceText lang
    OtherContract -> kindOtherText lang


contractStateText :: Language -> Day -> Contract -> Text
contractStateText lang today contract = case terminatedOn contract of
    Just day -> stateTerminatedText lang (T.show day)
    Nothing
        | isActiveOn today contract -> stateActiveText lang
        | today < contractStartsOn (contractContent contract) -> stateNotStartedText lang
        | otherwise -> stateExpiredText lang
