-- | 税務判定の記録（@owl tax assess@、FR-TAX-001〜004・014）：リクエストとレスポンス（Port）。再評価と判定の内容を共有する。
module Application.Port.Tax.AssessTax
    ( TaxContentRequest (..)
    , resolveTaxContent
    , AssessTaxRequest (..)
    , AssessTaxResponse (..)
    )
where

import Data.Text (Text)

import Data.Text qualified as T

import Application.Port.Resolve.Error
import Application.Port.Resolve.Reference (resolveEvidence)
import Application.Port.Resolve.Value (resolveAnswers)
import Domain.Book (BookState, bookEvidence, bookLegalRules)
import Domain.LegalRule
    ( LegalRule (ruleId)
    , RuleId
    , adoptedRuleSets
    , mkRuleId
    , ruleSetRules
    )
import Domain.Shared.Money (functionalMoney)
import Domain.Shared.Ref (EntityRef)
import Domain.Tax (TaxAssessmentInput (..), TaxCategory)
import Domain.Taxpayer (TaxPeriodId)


-- | 判定の内容。金額と税率は、書類の記載事項や利用者の判断から与える。
data TaxContentRequest = TaxContentRequest {
    tcCategory :: TaxCategory
    , tcRule :: Text
    -- ^ 判定に使う規則（版は課税期間から選ぶ）
    , tcRate :: Maybe Rational
    , tcTaxableAmount :: Maybe Integer
    , tcTaxAmount :: Maybe Integer
    , tcEvidence :: [Text]
    , tcAnswers :: [(Text, Bool)]
    -- ^ 規則の前提への回答（前提の名前と、満たすか）
    }
    deriving stock (Eq, Show)


-- | 対象と課税期間に、内容を合わせてドメインの入力にする。
resolveTaxContent
    :: BookState -> TaxContentRequest -> Resolving (EntityRef -> TaxPeriodId -> TaxAssessmentInput)
resolveTaxContent state request =
    ( \rule given evidence subject period ->
        TaxAssessmentInput {
            taxSubject = subject
            , taxPeriod = period
            , taxEvidence = evidence
            , taxCategory = tcCategory request
            , taxRate = tcRate request
            , taxableAmount = functionalMoney <$> tcTaxableAmount request
            , taxAmount = functionalMoney <$> tcTaxAmount request
            , taxRule = rule
            , taxCounterparty = Nothing
            , taxTransactionDay = Nothing
            , taxSupplierTotal = Nothing
            , taxAmountIncludedTotal = Nothing
            , taxAnswers = Just given
            }
    )
        <$> resolved (resolveRule state (tcRule request))
        <*> resolved (resolveAnswers (tcAnswers request))
        <*> traverse (resolved . resolveEvidence (bookEvidence state)) (tcEvidence request)


-- | 採用した規則の組のどれかにある規則。書き間違いを「規則がない」という判定として残さない。
resolveRule :: BookState -> Text -> Either [RequestError] RuleId
resolveRule state raw = case mkRuleId name of
    Nothing -> Left [MalformedReference name]
    Just wanted
        | any (any ((== wanted) . ruleId) . ruleSetRules) (adoptedRuleSets (bookLegalRules state)) ->
            Right wanted
        | otherwise -> Left [UnknownReference name]
    where
        name = T.strip raw


-- | 対象（事実・判断・仕訳など）と課税期間に対する判定。
data AssessTaxRequest = AssessTaxRequest {
    atSubject :: Text
    , atPeriod :: Text
    , atContent :: TaxContentRequest
    }
    deriving stock (Eq, Show)


-- | 記録した判定の短縮 ID。根拠と要確認の理由は読み取りモデルから示す。
newtype AssessTaxResponse = AssessTaxResponse {responseTaxAssessment :: Text}
    deriving stock (Eq, Show)
