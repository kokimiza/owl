{-# LANGUAGE OverloadedRecordDot #-}

-- | 並行して取り込んだ、同じ入出金の行の扱い（eyrie の設計書 8.4「同じ明細や証憑の取込」）。
module Domain.Ingestion.Overlap
    ( settleOverlap
    )
where

import Data.Foldable (minimumBy)
import Data.List.NonEmpty (NonEmpty, nonEmpty)
import Data.Maybe (isJust, isNothing)
import Data.Ord (comparing)
import Data.Set (Set)

import Data.Set qualified as Set

import Domain.Ingestion.Observation
import Domain.Ingestion.Row (rowBalance)


{- | 同じ入出金（'movementOf'）の行に、重複の扱いを付ける。

一台で続けて取り込めば、後の行には取込のときに元の行が示される。並行して取り込むと、どちらの行にも示されない。
そこで、記録された扱いだけから元の行を決める。扱いを決めた行があればそれを、なければ識別子の順で最初の行を元とする。
イベントを足さずに導くので、当てる順によらない。

利用者が未処理に戻した行（@reopened@）は、見た上で別の入出金としたものなので、重複にも元にもしない。
-}
settleOverlap :: Set ObservationId -> [Observation] -> [Observation]
settleOverlap reopened rows = case originalOf <$> nonEmpty (filter isUnaware rows) of
    Nothing -> rows
    Just original -> map (settle (observationId original)) rows
    where
        isUnaware row =
            isNothing row.duplicateCandidate && isOriginal row && Set.notMember (observationId row) reopened
        settle original row
            | isUnaware row && row.resolution == Unresolved && observationId row /= original =
                row {
                    duplicateCandidate = Just original
                    , resolution =
                        if isJust (rowBalance row.normalizedRow)
                            then Duplicate original FingerprintMatch
                            else Unresolved
                    }
            | otherwise = row


originalOf :: NonEmpty Observation -> Observation
originalOf = minimumBy (comparing \row -> (row.resolution == Unresolved, observationId row))
