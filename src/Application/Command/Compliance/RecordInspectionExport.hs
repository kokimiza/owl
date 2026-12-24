module Application.Command.Compliance.RecordInspectionExport (recordInspectionExport) where

import Data.List.NonEmpty qualified as NE
import Data.Text qualified as T

import Application.Command.Env
import Application.Command.Error (AppError)
import Application.Command.Run (commitCommands)
import Application.Port.Compliance.RecordInspectionExport
import Domain.Book (BookCommand (..), BookState)
import Domain.Shared.DateRange (rangeEnd, rangeStart)

import Domain.Preservation qualified as P


recordInspectionExport
    :: CommandEnv -> BookState -> InspectionRequest -> Either AppError (Committed ())
recordInspectionExport env state (InspectionRequest period rows) =
    commitCommands env state (NE.zipWith record (NE.iterate (+ 1) 1) rows)
    where
        record i (e, result) = WritePreservation (P.RecordInspectionExport period e result measure)
            where
                measure =
                    P.PreservationRecord
                        (freshId i env)
                        e
                        Nothing
                        P.ExportedForInspection
                        (envRecordedAt env)
                        (recordedBy env)
                        detail
                        Nothing
        detail = T.show (rangeStart period) <> "/" <> T.show (rangeEnd period)
