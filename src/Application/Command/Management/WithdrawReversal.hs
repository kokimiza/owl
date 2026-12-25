-- | 期首の取崩しの予定の取りやめ（FR-MGT-004、MG13）。元の仕訳は変えず、理由を残す。
module Application.Command.Management.WithdrawReversal
    ( withdrawReversal
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Application.Port.Management.WithdrawReversal
import Application.Port.Resolve.Error (resolved)
import Application.Port.Resolve.Reference (displayEntryIn, resolveEntry)
import Application.Port.Resolve.Value (resolveReason)
import Domain.Book (BookCommand (..), BookState, bookLedger)
import Domain.Management (ManagementCommand (WithdrawReversal))


withdrawReversal
    :: CommandEnv
    -> BookState
    -> WithdrawReversalRequest
    -> Either AppError (Committed WithdrawReversalResponse)
withdrawReversal env state request = do
    (original, reason) <-
        requested
            ( (,)
                <$> resolved (resolveEntry (bookLedger state) (wrvEntry request))
                <*> resolved (resolveReason "reason" (wrvReason request))
            )
    committed <- commitCommands env state (WriteManagement (WithdrawReversal original reason) :| [])
    pure (respond committed (\s -> WithdrawReversalResponse (displayEntryIn (bookLedger s) original)))
