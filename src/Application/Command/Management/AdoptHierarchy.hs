-- | 部門階層の版の採用（FR-MGT-002、MG6）。挙げなかった部門の位置は変えず、過去の版も変えない。
module Application.Command.Management.AdoptHierarchy (adoptHierarchy) where

import Data.List.NonEmpty (NonEmpty (..))

import Data.Text qualified as T

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Application.Port.Management.AdoptHierarchy
import Application.Port.Resolve.Error (resolved)
import Application.Port.Resolve.Value (resolveDepartment, resolveReason)
import Domain.Book (BookCommand (..), BookState, bookManagement)
import Domain.Management (ManagementCommand (AdoptHierarchyVersion), revisedParents)


adoptHierarchy
    :: CommandEnv
    -> BookState
    -> AdoptHierarchyRequest
    -> Either AppError (Committed AdoptHierarchyResponse)
adoptHierarchy env state request = do
    (changes, reason) <-
        requested
            ( (,)
                <$> traverse
                    (\(department, parent) -> (,) <$> named department <*> traverse named parent)
                    (ahParents request)
                <*> resolved (resolveReason "reason" (ahReason request))
            )
    let
        from = ahFrom request
    committed <-
        commitCommands
            env
            state
            (WriteManagement (AdoptHierarchyVersion from (revisedParents from changes management) reason) :| [])
    pure (respond committed (const (AdoptHierarchyResponse (T.show from))))
    where
        management = bookManagement state
        named = resolved . resolveDepartment management
