{-# LANGUAGE MultiWayIf #-}

-- | 報告の確定と、確定した報告の再現の確認（設計書 6.12）。
module Domain.Reporting.FinalizeService
    ( Finalization (..)
    , Reproduction (..)
    , verifyReport
    , finalize
    , finalizeEdition
    )
where

import Data.Data (Data)
import Data.Foldable (find)
import GHC.Generics (Generic)

import Data.Map.Strict qualified as Map
import Data.Text qualified as T

import Domain.Reporting.Digest
import Domain.Reporting.Edition
import Domain.Reporting.Error
import Domain.Reporting.State
import Domain.Reporting.Statement


data Finalization = NewReport ReportEvent | ExistingReport ReportId
    deriving stock (Data, Eq, Generic, Show)


data Reproduction = Reproduced | FiguresDiffer | CalculationVersionChanged
    deriving stock (Data, Eq, Generic, Show)


verifyReport :: ReportContext -> FinalizedReport -> Either ReportError Reproduction
verifyReport context finalized
    | reportAt spec /= snapshotTransaction context = Left ReportBasisMismatch
    | specificationVersion spec /= currentSpecificationVersion = Right CalculationVersionChanged
    | Just _ <- amendedTarget (reportLineage (finalizedEdition finalized)) =
        Right (reproducedWhen (statementFigures (finalizedStatement finalized)))
    | otherwise = do
        statement <- report context spec
        pure (reproducedWhen (statementFigures statement))
    where
        spec = finalizedSpec finalized
        -- 修正した版は台帳から再計算できないので、凍結した数値と digest の整合だけを確かめる。
        reproducedWhen figures =
            if digestReport (finalizedEdition finalized) figures == finalizedDigest finalized
                then Reproduced
                else FiguresDiffer


finalize
    :: ReportContext -> ReportId -> ReportSpec -> ReportState -> Either ReportError Finalization
finalize context i spec = finalizeEdition context i spec (originalEdition (reportKind spec))


finalizeEdition
    :: ReportContext
    -> ReportId
    -> ReportSpec
    -> ReportEdition
    -> ReportState
    -> Either ReportError Finalization
finalizeEdition context i spec edition state@(ReportState reports)
    | reportBasis spec == IncludingDrafts = Left ReportContainsDrafts
    | reportAt spec /= snapshotTransaction context = Left ReportBasisMismatch
    | T.null (T.strip (reportTitle edition)) = Left EmptyReportTitle
    | Just _ <- amendedTarget (reportLineage edition) = Left LineageMismatch
    | Just existing <- find sameVersion reports =
        Right (ExistingReport (finalizedId existing))
    | Map.member i reports = Left (DuplicateReportId i)
    | otherwise = do
        case reportLineage edition of
            Replaces target _ -> case findReport target state of
                Nothing -> Left (ReportNotFound target)
                Just old
                    | not (null (issuances old)) -> Left (IssuedReportCannotBeReplaced target)
                    | replaced target state -> Left (ReportAlreadyReplaced target)
                    | otherwise -> pure ()
            _ -> pure ()
        NewReport . ReportFinalized . freeze <$> report context spec
    where
        sameVersion saved = finalizedSpec saved == spec && reportLineage (finalizedEdition saved) == reportLineage edition
        freeze statement =
            FinalizedReport
                i
                spec
                (statement {statementStatus = Final})
                edition
                (digestReport edition (statementFigures statement))
                Nothing
                []
