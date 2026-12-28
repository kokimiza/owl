-- | 専門家に見せる資料の種類と、様式の出典（設計書 6.19.6）
module Query.Export.AdvisorDocument
    ( AdvisorDocument (..)
    , advisorDocumentCode
    , parseAdvisorDocument
    , advisorDocumentTitle
    , advisorSources
    , defaultAdvisorDocument
    )
where

import Control.Applicative ((<|>))
import Data.Text (Text)

import Data.Map.Strict qualified as Map

import Domain.Book (BookState, bookTaxpayer)
import Domain.LegalRule (TaxpayerType (..))
import Domain.Taxpayer
    ( Filing (..)
    , PeriodProfile (..)
    , currentProfiles
    , findProfileOn
    , findTaxpayer
    )
import Query.Export.Document
import Query.Export.Value


-- 専門家に見せる資料（FR-RUL-007、設計書 6.19.6） -------------------
--
-- 任意の出力で、どの操作の条件にもしない。専門家が確認したかどうかは入力させない。
-- 書類の様式そのものは作らず、数字・根拠（構成要素・規則の版と出典・方針・判断）・
-- 要確認の項目を出す。書類名と付表名は国税庁の様式一覧で確認した（2026-12-19）が、
-- 欄単位の対応付けは未確定として各数字に明記し、推測で欄に当てはめない。

data AdvisorDocument
    = AdvisorBlueReturn
    | AdvisorIncomeExpense
    | AdvisorConsumptionTax
    | AdvisorCorporateStatements
    | AdvisorAccountBreakdown
    | AdvisorBusinessOverview
    deriving stock (Bounded, Enum, Eq, Show)


advisorDocumentCode :: AdvisorDocument -> Text
advisorDocumentCode = \case
    AdvisorBlueReturn -> "blue-return"
    AdvisorIncomeExpense -> "income-expense"
    AdvisorConsumptionTax -> "consumption-tax"
    AdvisorCorporateStatements -> "corporate-statements"
    AdvisorAccountBreakdown -> "account-breakdown"
    AdvisorBusinessOverview -> "business-overview"


parseAdvisorDocument :: Text -> Maybe AdvisorDocument
parseAdvisorDocument raw =
    lookup raw [(advisorDocumentCode document, document) | document <- [minBound .. maxBound]]


advisorDocumentTitle :: AdvisorDocument -> Text
advisorDocumentTitle = \case
    AdvisorBlueReturn -> "所得税の青色申告決算書に対応する資料"
    AdvisorIncomeExpense -> "収支内訳書に対応する資料"
    AdvisorConsumptionTax -> "消費税及び地方消費税の確定申告書と付表に対応する資料"
    AdvisorCorporateStatements -> "法人の決算書（貸借対照表・損益計算書・株主資本等変動計算書）に対応する資料"
    AdvisorAccountBreakdown -> "勘定科目内訳明細書に対応する資料"
    AdvisorBusinessOverview -> "法人事業概況説明書に対応する資料"


-- | 書類名の一次資料（国税庁の様式一覧、2026-12-19 確認）。欄の対応は含まない。
advisorSources :: AdvisorDocument -> [ExportValue]
advisorSources document =
    [ ValueObject
        [ ("authority", text "国税庁")
        , ("title", text title)
        , ("url", text url)
        , ("checked_on", text "2026-12-19")
        , ("scope", text "document-and-appendix-names-only; field-mapping-undecided")
        ]
    | (title, url) <- sources
    ]
    where
        sources = case document of
            AdvisorBlueReturn -> [incomeTaxForms]
            AdvisorIncomeExpense -> [incomeTaxForms]
            AdvisorConsumptionTax ->
                [
                    ( "消費税及び地方消費税の申告書・添付書類等"
                    , "https://www.nta.go.jp/taxes/tetsuzuki/shinsei/shinkoku/shohi/06.htm"
                    )
                ]
            AdvisorCorporateStatements -> [breakdownForms]
            AdvisorAccountBreakdown -> [breakdownForms]
            AdvisorBusinessOverview -> [breakdownForms]
        incomeTaxForms =
            ( "確定申告書等の様式・手引き等（令和８年分の所得税及び復興特別所得税の確定申告分）"
            , "https://www.nta.go.jp/taxes/shiraberu/shinkoku/syotoku/r08.htm"
            )
        breakdownForms =
            ( "勘定科目内訳明細書の標準フォーム等（令和６年３月１日以後終了事業年度分）"
            , "https://www.e-tax.nta.go.jp/hojin/gimuka/csv_jyoho2_meisai_20240325a.htm"
            )


{- | 書類の指定がなければ、出力する期間の課税期間の属性（申告の種類・納税者の種類）から決める（6.19.6）。
期間の指定がなければ最も新しい課税期間。今の属性を、記録のない過去の期間に当てはめない。
-}
defaultAdvisorDocument :: ExportScope -> BookState -> AdvisorDocument
defaultAdvisorDocument scope state =
    maybe AdvisorBlueReturn documentOf (findTaxpayer (bookTaxpayer state) >>= profileOf)
    where
        profileOf = maybe newest findProfileOn (scopeTo scope <|> scopeFrom scope)
        newest = fmap snd . Map.lookupMax . Map.fromList . map (\p -> (profileRange p, p)) . currentProfiles
        documentOf profile = case (profileTaxpayerType profile, profileFiling profile) of
            (Corporation, _) -> AdvisorCorporateStatements
            (IndividualBusiness, BlueReturn) -> AdvisorBlueReturn
            -- 白色申告。事業をしていない個人も、収入と費用を並べる最も簡単な形で出す
            _ -> AdvisorIncomeExpense
