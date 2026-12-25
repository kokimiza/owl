-- | 定期取引の登録（FR-MGT-003）。仕訳は作らない。
module Application.Command.Management.RegisterRecurring
    ( registerRecurring
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Application.Port.Management.RegisterRecurring
import Application.Port.Resolve.Error (resolved)
import Application.Port.Resolve.Input (resolveTemplateLine)
import Application.Port.Resolve.Reference
    ( displayRecurringIn
    , resolveContract
    , resolveJournalTemplate
    )
import Application.Port.Resolve.Value (resolveAmount)
import Domain.Book
    ( BookCommand (..)
    , BookState
    , bookContracts
    , bookJournalTemplates
    , bookManagement
    )
import Domain.Management (ManagementCommand (RegisterRecurring), RecurringInput (..))


registerRecurring
    :: CommandEnv
    -> BookState
    -> RegisterRecurringRequest
    -> Either AppError (Committed RegisterRecurringResponse)
registerRecurring env state request = do
    content <-
        requested
            ( ( \source amounts contract ->
                    RecurringInput {
                        riDescription = rrDescription request
                        , riTemplate = source
                        , riSchedule = rrSchedule request
                        , riAmounts = [(rrFrom request, amounts) | not (null amounts)]
                        , riStartsOn = rrFrom request
                        , riEndsOn = rrTo request
                        , riContract = contract
                        }
              )
                <$> either
                    (fmap Left . resolved . resolveJournalTemplate (bookJournalTemplates state))
                    (fmap Right . traverse (resolveTemplateLine state))
                    (rrPattern request)
                <*> traverse (\(n, amount) -> (n,) <$> resolved (resolveAmount amount)) (rrAmounts request)
                <*> traverse (resolved . resolveContract (bookContracts state)) (rrContract request)
            )
    let
        recurring = freshId 1 env
    committed <- commitCommands env state (WriteManagement (RegisterRecurring recurring content) :| [])
    pure
        ( respond
            committed
            (\s -> RegisterRecurringResponse (displayRecurringIn (bookManagement s) recurring))
        )
