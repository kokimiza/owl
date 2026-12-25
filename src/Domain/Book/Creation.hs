-- | 帳簿の作成：設定・拠点・最初の会計年度・標準の科目・既定の方針・組織を一つの Tx で決める（設計書 6.1）。
module Domain.Book.Creation
    ( createInitialState
    )
where

import Control.Monad (foldM)
import Data.Bifunctor (first)
import Data.Time.Calendar (Day)

import Domain.Book.Command
import Domain.Book.Settings hiding (applyEvent)
import Domain.Book.StandardChart (standardAccountCommands)
import Domain.Book.State hiding (hasAnyTransaction, hasTransaction, recordTransaction)
import Domain.Event
import Domain.Shared.Reason (mkReason)

import Domain.Book.Account qualified as Account
import Domain.Book.Settings qualified as Settings
import Domain.Master.Office qualified as Office
import Domain.Membership qualified as Membership
import Domain.Period.FiscalYear qualified as Period
import Domain.Policy qualified as Policy


createInitialState
    :: BookState
    -> BookId
    -> BookInput
    -> (Office.OfficeId, Office.OfficeInput)
    -> Day
    -> Day
    -> [Account.AccountId]
    -> Membership.OrganizationId
    -> Membership.OrganizationFounder
    -> Either [BookError] [DomainEvent]
createInitialState state i settings (officeId, office) start end ids org founder = do
    created <- BookEvent <$> first (map BookSettingError) (Settings.createBook i settings)
    offices <-
        first
            (map BookOfficeError)
            (Office.decide (Office.RegisterOffice officeId office) (bookOffices state))
    period <-
        PeriodEvent
            <$> first (map BookPeriodError) (Period.decide (Period.AddFiscalYear start end) (bookYears state))
    accounts <- maybe (Left [InsufficientStandardAccountIds]) Right (standardAccountCommands ids)
    (_, accountEvents) <- foldM addAccount (bookChart state, []) accounts
    reason <- first (const [DefaultPolicyReasonInvalid]) (mkReason "帳簿作成時の既定方針")
    policies <-
        first
            (map BookPolicyError)
            ( Policy.decide
                Nothing
                (Policy.AdoptPolicyVersion Policy.defaultPolicyId Policy.defaultPolicyContent start reason)
                (bookPolicies state)
            )
    pure
        ( created
            : MembershipEvent
                ( Membership.OrganizationCreated
                    org
                    (Membership.founderRootKey founder)
                    (Membership.founderPeer founder)
                    (Membership.founderSigningKey founder)
                    (Membership.founderExchangeKey founder)
                )
            : map OfficeEvent offices
                <> (period : reverse accountEvents)
                <> map PolicyEvent policies
        )
    where
        addAccount (chart, events) account = do
            event <-
                first
                    (map BookAccountError)
                    (Account.decide (const (Account.AccountUsage True False)) account chart)
            pure (Account.applyEvent chart event, AccountEvent event : events)
