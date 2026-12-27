-- | 届いた納税者・税務・期限の記録の、やり直し（eyrie の設計書 8.4「納税者の属性・消費税の計算方式」「契約・期間配分・期限」）。
module Domain.Book.Step.Tax
    ( redecideTaxpayer
    , redecideTax
    , redecideDeadline
    )
where

import Data.Bifunctor (bimap)
import Data.List.NonEmpty (NonEmpty (..))

import Domain.Book (BookError (..))
import Domain.Book.Context
import Domain.Book.State
import Domain.Book.Step.Cell
import Domain.Book.Step.Writers
import Domain.Event

import Domain.Deadline qualified as Deadline
import Domain.Tax qualified as Tax
import Domain.Taxpayer qualified as Taxpayer


-- | @knew@ は、その範囲の今の値を、書いた人が知っていたか（以下も同じ）。
redecideTaxpayer
    :: (Cell -> Bool) -> Taxpayer.TaxpayerEvent -> BookState -> Either [BookError] [DomainEvent]
redecideTaxpayer knew event state =
    bimap
        (map BookTaxpayerError)
        (map TaxpayerEvent)
        (Taxpayer.receive knewProfile' (taxpayerContext state) event (bookTaxpayer state))
    where
        knewProfile' = case event of
            Taxpayer.ConsumptionTaxMethodSelected m -> knew (TaxProfileCell (Taxpayer.methodPeriod m))
            _ -> True


redecideTax :: Knowledge -> Tax.TaxEvent -> BookState -> Either [BookError] [DomainEvent]
redecideTax known event state =
    bimap (map BookTaxError) (map TaxEvent) (Tax.receive knewChecks contexts event (bookTax state))
    where
        knewChecks = maybe True (knewAll known . OfRegistration) (Tax.supplierIn event)
        contexts = case event of
            Tax.TaxAssessed a -> contextsFor a
            Tax.TaxReassessed a _ _ -> contextsFor a
            Tax.RegistrationChecked _ -> taxContext state :| []
        contextsFor a =
            let
                period = Tax.taxPeriod (Tax.taxAssessmentInput a)
            in
                taxContextsOf
                    KnownPremises {
                        knewProfile = knewCell known (TaxProfileCell period)
                        , knewMethod = knewCell known (TaxMethodCell period)
                        , knewPolicy = knewCell known PolicyCell
                        }
                    period
                    state


redecideDeadline
    :: (Cell -> Bool) -> Deadline.DeadlineEvent -> BookState -> Either [BookError] [DomainEvent]
redecideDeadline knew event state =
    bimap
        (map BookDeadlineError)
        (map DeadlineEvent)
        ( Deadline.decide
            (receivedDeadlineContext knewBasis state)
            (Deadline.commandOf event)
            (bookDeadlines state)
        )
    where
        knewBasis = \case
            Deadline.TaxDeadlineKey _ period -> knew (TaxProfileCell period)
            Deadline.ContractDeadlineKey i _ _ -> knew (ContractCell i) && knew (ContractEndCell i)
