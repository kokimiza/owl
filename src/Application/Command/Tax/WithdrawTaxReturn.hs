-- | 誤って記録した申告を取り下げる（FR-AMD-004）。記録と理由は残り、正しい内容は新しく記録する。
module Application.Command.Tax.WithdrawTaxReturn (withdrawTaxReturn) where

import Data.List.NonEmpty (NonEmpty (..))

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Application.Port.Resolve.Error (resolved)
import Application.Port.Resolve.Reference (displayTaxReturnIn, resolveTaxReturn)
import Application.Port.Resolve.Value (resolveReason)
import Application.Port.Tax.WithdrawTaxReturn
import Domain.Book (BookCommand (..), BookState, bookTaxReturns)
import Domain.TaxReturn (TaxReturnCommand (WithdrawTaxReturn))


withdrawTaxReturn
    :: CommandEnv
    -> BookState
    -> WithdrawTaxReturnRequest
    -> Either AppError (Committed WithdrawTaxReturnResponse)
withdrawTaxReturn env state request = do
    (i, reason) <-
        requested
            ( (,)
                <$> resolved (resolveTaxReturn (bookTaxReturns state) (wrReturn request))
                <*> resolved (resolveReason "reason" (wrReason request))
            )
    committed <- commitCommands env state (WriteTaxReturn (WithdrawTaxReturn i reason) :| [])
    pure (respond committed (\s -> WithdrawTaxReturnResponse (displayTaxReturnIn (bookTaxReturns s) i)))
