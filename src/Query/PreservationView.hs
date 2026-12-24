{- | 読み取りモデル：法定保存の状況（@owl compliance status@・@retention@、設計書 6.20、FR-PRS-005・FR-RET-001）。

証憑ごとに、保存区分・取引の日・最新の評価（要件ごとの所見と使った規則）・保存義務の期限を示す。
評価がなければ未評価のまま示し、適合とみなさない。評価を作り直すのは 'reassessCompliance' だけ。
-}
module Query.PreservationView
    ( PreservationRow (..)
    , preservationRows
    , electronicRows
    , isSettled
    , RetentionRow (..)
    , retentionRows
    )
where

import Data.List (sortOn)
import Data.Maybe (listToMaybe)
import Data.Time.Calendar (Day)
import Data.Time.Clock (utctDay)

import Domain.Book (BookState, bookEvidence, bookPreservation)
import Domain.Preservation

import Domain.Evidence qualified as E


data PreservationRow = PreservationRow {
    rowEvidence :: E.EvidenceId
    , rowProfile :: PreservationProfile
    -- ^ 記録した分類。なければ取得の方法から導く
    , rowTransactionDay :: Day
    -- ^ 規則を選ぶ日（原本を取得した日。評価と同じ）
    , rowLatest :: Maybe ComplianceAssessment
    }
    deriving stock (Eq, Show)


-- | 現在の（取り下げ・差し替えのない）証憑の状況を、取引の日の順に並べる。
preservationRows :: BookState -> [PreservationRow]
preservationRows state =
    sortOn
        (\r -> (rowTransactionDay r, rowEvidence r))
        [ PreservationRow
            i
            profile
            (utctDay (E.acquiredAt acquisition))
            (listToMaybe (findAssessmentsOf i preservation))
        | e <- E.findAllEvidence (bookEvidence state)
        , E.evidenceStatus e == E.Current
        , let
            i = E.evidenceId e
            acquisition = E.artifactAcquisition (E.originalArtifact e)
            profile =
                maybe
                    (classify (E.acquisitionMethod acquisition))
                    classifiedProfile
                    (findClassification i preservation)
        ]
    where
        preservation = bookPreservation state


electronicRows :: BookState -> [PreservationRow]
electronicRows = filter ((== ElectronicTransactionPreservation) . rowProfile) . preservationRows


-- | 最新の評価が適合か対象外（未評価・要確認・不適合は対応が要る）。
isSettled :: PreservationRow -> Bool
isSettled row = (complianceResult <$> rowLatest row) `elem` [Just Compliant, Just NotApplicable]


data RetentionRow = RetentionRow {
    retentionOf :: PreservationObligation
    , retentionState :: RetentionStatus
    -- ^ @today@ における状態。期限を過ぎても削除してよいとは限らない
    }
    deriving stock (Eq, Show)


-- | 解除していない保存義務。複数あれば、それぞれの期限を示す（最も長いものが効く）。
retentionRows :: Day -> BookState -> [RetentionRow]
retentionRows today state =
    [ RetentionRow o (retentionStatus today (recordedResult (latestRetention o)))
    | o <- allObligations (bookPreservation state)
    , isActiveObligation o
    ]
