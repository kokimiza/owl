-- | 帳簿の作成（UC-001）。帳簿・初回拠点・会計年度・標準勘定科目・既定方針を一つの Tx で作る。
module Application.Command.Book.CreateBook
    ( createBook
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Application.Port.Book.CreateBook
import Application.Port.Resolve.Error (resolved)
import Application.Port.Resolve.Input (toOfficeInput)
import Application.Port.Resolve.Value (resolveCurrency)
import Domain.Book (BookCommand (..), BookError (..), BookState)
import Domain.Book.Settings (BookInput (..), Entity (..))
import Domain.Book.StandardChart (standardAccountCount)
import Domain.Shared.Id (displayId)


createBook
    :: CommandEnv -> BookState -> CreateBookRequest -> Either AppError (Committed CreateBookResponse)
createBook env state request = do
    currency <- requested (resolved (resolveCurrency (cbCurrency request)))
    let
        book = freshId 1 env
        accounts = [freshId (1 + i) env | i <- [1 .. standardAccountCount]]
        office = freshId (2 + standardAccountCount) env
        input =
            BookInput {
                bookName = cbName request
                , accountingEntity = Entity (cbEntityName request) (cbEntityKind request)
                , functionalCurrency = currency
                , displayTimeZone = cbTimeZone request
                }
    founder <- maybe (Left (Rejected [FounderUnavailable])) Right (envFounder env)
    committed <-
        commitCommands
            env
            state
            ( CreateBook
                book
                input
                office
                (toOfficeInput (cbOffice request))
                (cbYearStart request)
                (cbYearEnd request)
                accounts
                (freshId (3 + standardAccountCount) env)
                founder
                :| []
            )
    pure (CreateBookResponse (displayId book) <$ committed)
