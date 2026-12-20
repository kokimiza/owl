{- | コントローラー共通：契約の内容の入力欄（設計書 6.26）。

登録と変更で同じ欄を使い、欄の型だけを画面ごとに分ける。
ここで止めるのは読めない入力だけで、妥当性はドメインが判断する。
-}
module Interface.Controller.Contract.ContractForm
    ( ContractFields (..)
    , contractContentOf
    , contractFieldValues
    , emptyContractFieldValues
    )
where

import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Time.Calendar (Day)
import Text.Read (readMaybe)

import Data.Text qualified as T

import Application.Port.Contract.Input (ContractContentInput (..))
import Domain.Contract
    ( BillingCycle (..)
    , ContractInput (..)
    , PaymentTerms (..)
    , RenewalTerms (..)
    , cycleMonths
    )
import Domain.Shared.Money (Currency (..), Money (..), minor)
import Interface.Catalog.Token
    ( RenewalChoice (..)
    , contractKindTokens
    , defaultContractKind
    , defaultRenewal
    , digitSeparator
    , renewalTokens
    , tokenOf
    )
import Interface.Controller.Form


-- | 契約の内容の欄。画面ごとの欄の型へ写すための束。
data ContractFields f = ContractFields {
    cfTitle :: f
    , cfKind :: f
    , cfCounterparty :: f
    , cfStartsOn :: f
    , cfEndsOn :: f
    , cfRenewal :: f
    , cfRenewalMonths :: f
    , cfNoticeDays :: f
    , cfAmount :: f
    , cfCycleMonths :: f
    , cfFirstPayment :: f
    , cfNote :: f
    }


contractContentOf :: Ord f => ContractFields f -> Form f -> Fields f ContractContentInput
contractContentOf fields form =
    ( \title kind counterparty startsOn endsOn renewal' noticeDays payment' note ->
        ContractContentInput
            title
            kind
            counterparty
            startsOn
            endsOn
            renewal'
            noticeDays
            (paymentOf startsOn payment')
            note
    )
        <$> text form (cfTitle fields)
        <*> choice form (cfKind fields) contractKindTokens
        <*> optional form (cfCounterparty fields)
        <*> date form (cfStartsOn fields)
        <*> optionalDate form (cfEndsOn fields)
        <*> renewal
        <*> integerOrZero (cfNoticeDays fields)
        <*> paymentParts
        <*> optional form (cfNote fields)
    where
        renewal =
            ( \choice' months -> case choice' of
                RenewalNone -> NoRenewal
                RenewalManual -> ManualRenewal
                RenewalAuto -> AutoRenewal months
            )
                <$> choice form (cfRenewal fields) renewalTokens
                <*> integerOrZero (cfRenewalMonths fields)
        paymentParts =
            (,,)
                <$> optionalAmount (cfAmount fields)
                <*> integerOrZero (cfCycleMonths fields)
                <*> optionalDate form (cfFirstPayment fields)
        paymentOf startsOn (amount, cycle, first) = case amount of
            Nothing -> Nothing
            Just value ->
                Just
                    ( PaymentTerms
                        (Money JPY value)
                        (BillingCycle (max 1 cycle))
                        (fromMaybe startsOn first)
                    )
        integerOrZero key =
            parsed
                form
                key
                (\raw -> if T.null raw then Just 0 else readMaybe (T.unpack raw))
                NotAnAmount
        optionalAmount key =
            parsed
                form
                key
                ( \raw ->
                    if T.null raw
                        then Just Nothing
                        else Just <$> readMaybe (T.unpack (T.filter (/= digitSeparator) raw))
                )
                NotAnAmount


-- | 今の契約の内容を欄の初期値にする。取引先は表示形式で渡す。
contractFieldValues :: ContractFields f -> Maybe Text -> ContractInput -> [(f, Text)]
contractFieldValues fields counterparty content =
    [ (cfTitle fields, contractTitle content)
    , (cfKind fields, tokenOf contractKindTokens (contractKind content))
    , (cfCounterparty fields, fromMaybe mempty counterparty)
    , (cfStartsOn fields, showDay (contractStartsOn content))
    , (cfEndsOn fields, maybe mempty showDay (contractEndsOn content))
    , (cfRenewal fields, renewalToken)
    , (cfRenewalMonths fields, renewalMonths)
    , (cfNoticeDays fields, T.show (contractNoticeDays content))
    , (cfAmount fields, maybe mempty (T.show . minor . paymentAmount) payment)
    , (cfCycleMonths fields, maybe mempty (T.show . cycleMonths . paymentCycle) payment)
    , (cfFirstPayment fields, maybe mempty (showDay . firstPaymentOn) payment)
    , (cfNote fields, fromMaybe mempty (contractNote content))
    ]
    where
        payment = contractPayment content
        (renewalToken, renewalMonths) = case contractRenewal content of
            NoRenewal -> (tokenOf renewalTokens RenewalNone, mempty)
            ManualRenewal -> (tokenOf renewalTokens RenewalManual, mempty)
            AutoRenewal months -> (tokenOf renewalTokens RenewalAuto, T.show months)


emptyContractFieldValues :: ContractFields f -> Day -> [(f, Text)]
emptyContractFieldValues fields today =
    [ (cfTitle fields, mempty)
    , (cfKind fields, defaultContractKind)
    , (cfCounterparty fields, mempty)
    , (cfStartsOn fields, showDay today)
    , (cfEndsOn fields, mempty)
    , (cfRenewal fields, defaultRenewal)
    , (cfRenewalMonths fields, mempty)
    , (cfNoticeDays fields, mempty)
    , (cfAmount fields, mempty)
    , (cfCycleMonths fields, mempty)
    , (cfFirstPayment fields, mempty)
    , (cfNote fields, mempty)
    ]
