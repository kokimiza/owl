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
import Data.Maybe (isNothing)
import Data.Time.Calendar (Day)
import Data.Time.Clock (UTCTime, utctDay)

import Domain.Book (BookState, bookEvidence, bookPreservation, preservationContext)
import Domain.Preservation
import Domain.Preservation.Reassessment (isSettledResult, lapsedAssessment, latestAssessment)

import Domain.Evidence qualified as E


data PreservationRow = PreservationRow {
    rowEvidence :: E.EvidenceId
    , rowProfile :: PreservationProfile
    -- ^ 記録した分類。なければ取得の方法から導く
    , rowTransactionDay :: Day
    -- ^ 規則を選ぶ日（原本を取得した日。評価と同じ）
    , rowLatest :: Maybe ComplianceAssessment
    , rowLapsed :: Maybe Evaluation
    -- ^ 適合か対象外と評価したのに、今の前提では成り立たないなら、今の計算の結果
    }
    deriving stock (Eq, Show)


-- | @now@ の時点の、有効な（取り下げ・差し替えのない）証憑の状況を、取引の日の順に並べる。
preservationRows :: UTCTime -> BookState -> [PreservationRow]
preservationRows now state =
    sortOn
        (\r -> (rowTransactionDay r, rowEvidence r))
        [ PreservationRow
            i
            profile
            (utctDay (E.acquiredAt acquisition))
            (latestAssessment i preservation)
            (lapsedAssessment (preservationContext state) now preservation i)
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


electronicRows :: UTCTime -> BookState -> [PreservationRow]
electronicRows = (filter ((== ElectronicTransactionPreservation) . rowProfile) .) . preservationRows


-- | 最新の評価が適合か対象外か、事業の規則では判定しないもので、今も成り立つ（未評価・要確認・不適合と、成り立たなくなった評価は対応が要る）。
isSettled :: PreservationRow -> Bool
isSettled row = maybe False (hasNothingLeft . complianceResult) (rowLatest row) && isNothing (rowLapsed row)
    where
        hasNothingLeft result = isSettledResult result || result == NotJudged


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
