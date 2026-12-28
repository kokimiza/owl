-- | 他の集約から読む事実（設計書 6.20）。
module Domain.Preservation.Context
    ( EvidenceFacts (..)
    , PreservationContext (..)
    , requireProfile
    , requireRuleSet
    , requireEvidence
    )
where

import Data.Time.Calendar (Day)

import Domain.Evidence (AcquisitionMethod, DocumentKind, ScanInfo, SearchItem)
import Domain.LegalRule (RuleSet, RuleSetVersion)
import Domain.Preservation.Compliance
import Domain.Preservation.Error
import Domain.Shared.DateRange (DateRange)
import Domain.Shared.Id
import Domain.Storage (LocationId)
import Domain.Taxpayer (PeriodProfile (..), TaxPeriodId)


-- | 証憑について他の集約から読む事実。
data EvidenceFacts = EvidenceFacts {
    factAcquisition :: AcquisitionMethod
    , factAcquiredOn :: Day
    -- ^ 取得（授受）した日。電子取引の取引の日として使う
    , factScan :: Maybe ScanInfo
    -- ^ スキャンした原本の読み取りの事実（スキャナ保存の評価に使う）
    , factDocumentKind :: Maybe DocumentKind
    -- ^ 書類の業務上の種類（重要書類・一般書類の判定に使う）
    , factUnsearchable :: [SearchItem]
    -- ^ 確認済みの値がなく、検索で見つけられない項目
    }


data PreservationContext = PreservationContext {
    evidenceFacts :: Id 'KEvidence -> Maybe EvidenceFacts
    , profileOf :: TaxPeriodId -> Maybe PeriodProfile
    , profileOn :: Day -> Maybe PeriodProfile
    , ruleSetOf :: RuleSetVersion -> Maybe RuleSet
    , businessYearOf :: PeriodProfile -> Maybe DateRange
    -- ^ 課税期間の属性が指す事業年度（個人は暦年）
    , locationFacts :: Id 'KEvidence -> [LocationFact]
    , locationOf :: LocationId -> Maybe (Id 'KEvidence)
    }


requireProfile :: PreservationContext -> TaxPeriodId -> Either [PreservationError] PeriodProfile
requireProfile context period = maybe (Left [TaxPeriodNotFound period]) Right (profileOf context period)


requireRuleSet :: PreservationContext -> RuleSetVersion -> Either [PreservationError] RuleSet
requireRuleSet context version = maybe (Left [RuleSetNotAdopted version]) Right (ruleSetOf context version)


requireEvidence :: PreservationContext -> Id 'KEvidence -> Either [PreservationError] EvidenceFacts
requireEvidence context e = maybe (Left [EvidenceNotFound e]) Right (evidenceFacts context e)
