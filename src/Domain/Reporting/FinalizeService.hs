{-# LANGUAGE MultiWayIf #-}

-- | 報告の確定と、確定した報告の再現の確認（設計書 6.12）。
module Domain.Reporting.FinalizeService
    ( Finalization (..)
    , Reproduction (..)
    , verifyReport
    , reproduceBreakdown
    , finalize
    , finalizeEdition
    , hasSameAmounts
    )
where

import Data.Data (Data)
import Data.Foldable (find)
import GHC.Generics (Generic)

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Domain.Reporting.Breakdown (Breakdown)
import Domain.Reporting.Digest
import Domain.Reporting.Edition
import Domain.Reporting.Error
import Domain.Reporting.Figure (Figure (..))
import Domain.Reporting.State
import Domain.Reporting.Statement
import Domain.Shared.Money (Money (..))
import Domain.Shared.Text (isBlank)


data Finalization = NewReport ReportEvent | ExistingReport ReportId
    deriving stock (Data, Eq, Generic, Show)


data Reproduction = Reproduced | FiguresDiffer | CalculationVersionChanged
    deriving stock (Data, Eq, Generic, Show)


{- | 確定した報告を、基準 Tx の時点の台帳から再現できるか（FR-RPT-017）。修正した版の数値は台帳から計算できないので、
保存した数値の要約だけを確かめる。寄与明細は、どの版でも計算し直して確かめる。
-}
verifyReport :: ReportContext -> FinalizedReport -> Either ReportError Reproduction
verifyReport context finalized
    | reportAt spec /= snapshotTransaction context = Left ReportBasisMismatch
    | specificationVersion spec /= currentSpecificationVersion = Right CalculationVersionChanged
    | otherwise = do
        contributed <- breakdown context spec
        figures <- case amendedTarget (reportLineage edition) of
            Just _ -> Right (statementFigures (finalizedStatement finalized))
            Nothing -> statementFigures <$> report context spec
        pure
            if figures == statementFigures (finalizedStatement finalized)
                && matchesSeal edition figures contributed (finalizedSeal finalized)
                then Reproduced
                else FiguresDiffer
    where
        spec = finalizedSpec finalized
        edition = finalizedEdition finalized


{- | 確定した報告の寄与明細を、基準 Tx の時点の台帳から計算し直す（6.12.5）。確定したときの要約と合わなければ、
何も返さない（別のものを当時の根拠として見せない）。
-}
reproduceBreakdown :: ReportContext -> FinalizedReport -> Maybe Breakdown
reproduceBreakdown context finalized = case breakdown context (finalizedSpec finalized) of
    Right contributed
        | matchesSeal
            (finalizedEdition finalized)
            (statementFigures (finalizedStatement finalized))
            contributed
            (finalizedSeal finalized) ->
            Just contributed
    _ -> Nothing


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
    | isBlank (reportTitle edition) = Left EmptyReportTitle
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
        (\statement -> NewReport . ReportFinalized . freeze statement)
            <$> report context spec
            <*> breakdown context spec
    where
        sameVersion saved = finalizedSpec saved == spec && reportLineage (finalizedEdition saved) == reportLineage edition
        freeze statement contributed =
            FinalizedReport
                i
                spec
                (statement {statementStatus = Final})
                edition
                (sealReport edition (statementFigures statement) contributed)
                Nothing
                Set.empty


{- | 締めた端末と、同じ報告を確定したことになるか。明細ごとの寄与・科目ごとの金額・報告の条件を比べる。

科目の名称・番号・階層は比べない。並行して変えられ、金額を変えない。表示行が確定したときの要約と合うことも確かめる。
-}
hasSameAmounts :: FinalizedReport -> FinalizedReport -> Bool
hasSameAmounts a b = all isSealed [a, b] && conditions a == conditions b && amounts a == amounts b
    where
        figures = statementFigures . finalizedStatement
        isSealed r = digestFigures (finalizedEdition r) (figures r) == sealedFigures (finalizedSeal r)
        conditions r =
            ( (finalizedId r, finalizedSpec r, finalizedEdition r, approvedOn r, issuances r)
            , sealedContributions (finalizedSeal r)
            , (finalizedStatement r) {statementFigures = []}
            )
        amounts = Map.filter (any (/= 0)) . Map.fromListWith (zipWith (+)) . concatMap own . figures
        -- 内訳のある行は、内訳の合計との差だけを数える。階層が変わっても同じになる
        own figure =
            ( maybe (Left (figureKey figure)) Right (figureAccount figure)
            , [ownOf figureDebit figure, ownOf figureCredit figure]
                <> [minor (figureAmount figure) | null (figureChildren figure)]
            )
                : concatMap own (figureChildren figure)
        ownOf side figure = minor (side figure) - sum (map (minor . side) (figureChildren figure))
