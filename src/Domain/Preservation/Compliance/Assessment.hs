-- | 法定保存の評価の入力と、評価の記録（設計書 6.20.4、FR-PRS-005）。
module Domain.Preservation.Compliance.Assessment
    ( ComplianceId
    , ComplianceInput (..)
    , ComplianceAssessment (..)
    )
where

import Data.Data (Data)
import Data.Time.Calendar (Day)
import Data.Time.Clock (NominalDiffTime, UTCTime)
import GHC.Generics (Generic)

import Domain.Evidence (DocumentKind (..), ScanInfo (..), SearchItem)
import Domain.LegalRule (LegalRuleRef, RuleSetVersion)
import Domain.Preservation.Classification (PreservationProfile (..))
import Domain.Preservation.Compliance.Finding
import Domain.Preservation.Measure (PreservationRecord (..))
import Domain.Preservation.Obligation
import Domain.Preservation.Practice
import Domain.Shared.Id
import Domain.Taxpayer (PeriodProfile (..))


type ComplianceId = Id 'KCompliance


-- | 評価の入力（他の集約から集めた事実）。
data ComplianceInput = ComplianceInput {
    ciClassification :: Maybe PreservationProfile
    , ciObligations :: [PreservationObligation]
    , ciRecords :: [PreservationRecord]
    , ciTaxProfile :: Maybe PeriodProfile
    -- ^ 取引の日を含む課税期間の属性
    , ciDeclaration :: Maybe PracticeDeclaration
    , ciLocations :: [LocationFact]
    , ciTransactionDay :: Day
    , ciNow :: UTCTime
    , ciFreshness :: NominalDiffTime
    -- ^ 原本の確認を新しいとみなす長さ
    , ciScan :: Maybe ScanInfo
    -- ^ スキャンした原本の読み取りの事実（スキャナ保存の評価に使う）
    , ciDocumentKind :: Maybe DocumentKind
    -- ^ 書類の業務上の種類（重要書類・一般書類の判定に使う）
    , ciUnsearchable :: [SearchItem]
    -- ^ 確認済みの値がなく、検索で見つけられない項目
    }


-- | 評価の記録（追記のみ。FR-PRS-005 の根拠を含む）。
data ComplianceAssessment = ComplianceAssessment {
    complianceId :: ComplianceId
    , complianceEvidence :: Id 'KEvidence
    , complianceResult :: ComplianceResult
    , complianceRules :: [LegalRuleRef]
    , complianceRuleSet :: Maybe RuleSetVersion
    , complianceFindings :: [Finding]
    , complianceLocations :: [LocationFact]
    , complianceEvaluatedAt :: UTCTime
    , complianceSupersedes :: Maybe ComplianceId
    }
    deriving stock (Data, Eq, Generic, Show)
