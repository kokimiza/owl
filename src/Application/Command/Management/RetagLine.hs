-- | 確定した明細の割当の変更（FR-MGT-001、MG4）。仕訳は変えない。
module Application.Command.Management.RetagLine (retagLine) where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (fromMaybe)

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Application.Port.Management.RetagLine
import Application.Port.Resolve.Error (resolved)
import Application.Port.Resolve.Input (resolveAxis, resolveAxisValues)
import Application.Port.Resolve.Reference (displayLineIn, resolveLine)
import Application.Port.Resolve.Value (resolveReason)
import Domain.Book (BookCommand (..), BookState, bookLedger, bookManagement)
import Domain.Ledger.JournalEntry (findEntry, findLine)
import Domain.Management (ManagementCommand (ReassignLineTags), effectiveTags)
import Domain.Management.Tags (emptyLineTags, withAxisValue, withoutAxis)
import Domain.Shared.Id (LineId (..))


retagLine
    :: CommandEnv
    -> BookState
    -> RetagLineRequest
    -> Either AppError (Committed RetagLineResponse)
retagLine env state request = do
    (LineId entry number, assigned, cleared, reason) <-
        requested
            ( (,,,)
                <$> resolved (resolveLine ledger (rlLine request))
                <*> resolveAxisValues state (rlAssign request)
                <*> traverse (resolved . resolveAxis state) (rlClear request)
                <*> resolved (resolveReason "reason" (rlReason request))
            )
    let
        current =
            fromMaybe emptyLineTags do
                found <- findEntry entry ledger
                effectiveTags (bookManagement state) found <$> findLine number found
        tags = foldr withAxisValue (foldr withoutAxis current cleared) assigned
    committed <-
        commitCommands env state (WriteManagement (ReassignLineTags entry number tags reason) :| [])
    pure
        (respond committed (\s -> RetagLineResponse (displayLineIn (bookLedger s) (LineId entry number))))
    where
        ledger = bookLedger state
