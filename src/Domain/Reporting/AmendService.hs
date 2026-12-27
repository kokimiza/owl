{-# LANGUAGE MultiWayIf #-}

-- | 交付した報告を修正した版の確定（設計書 6.17.8、RV5・RV7）。
module Domain.Reporting.AmendService
    ( amendReport
    )
where

import Data.Foldable (find)

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Domain.Reporting.Amendment
import Domain.Reporting.Digest
import Domain.Reporting.Edition
import Domain.Reporting.Error
import Domain.Reporting.FinalizeService
import Domain.Reporting.State
import Domain.Reporting.Statement
import Domain.Shared.Text (isBlank)


{- | 交付済みの版を修正した版を確定する（6.17.8、RV5・RV7）。数値は凍結した版から計算し、台帳を再計算しない。
仕様（基準 Tx を含む）は元の版のものを引き継ぎ、元の版は変えない。
-}
amendReport
    :: AmendContext -> ReportId -> ReportEdition -> ReportState -> Either ReportError Finalization
amendReport context i edition state@(ReportState reports) = do
    targetId <- maybe (Left LineageMismatch) Right (amendedTarget (reportLineage edition))
    target <- maybe (Left (ReportNotFound targetId)) Right (findReport targetId state)
    let
        spec = finalizedSpec target
        frozen = finalizedStatement target
        sameVersion saved = finalizedSpec saved == spec && reportLineage (finalizedEdition saved) == reportLineage edition
    if
        | isBlank (reportTitle edition) -> Left EmptyReportTitle
        | null (issuances target) -> Left (AmendedReportNotIssued targetId)
        | Just existing <- find sameVersion reports -> Right (ExistingReport (finalizedId existing))
        | Map.member i reports -> Left (DuplicateReportId i)
        | otherwise -> do
            figures <- case reportLineage edition of
                Reclassifies _ _ -> reclassify (amendChart context) (reportKind spec) (statementFigures frozen)
                _ -> restate context spec (statementFigures frozen)
            pure
                ( NewReport
                    ( ReportFinalized
                        ( FinalizedReport
                            i
                            spec
                            frozen {statementFigures = figures}
                            edition
                            (sealAmended (finalizedSeal target) edition figures)
                            Nothing
                            Set.empty
                        )
                    )
                )
