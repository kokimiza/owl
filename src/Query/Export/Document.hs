-- | 出力の形式・範囲・欠落と、符号化する前の文書
module Query.Export.Document
    ( ExportFormat (..)
    , ExportScope (..)
    , emptyExportScope
    , ExportOmission (..)
    , omissionCode
    , ExportValue (..)
    , ExportTable (..)
    , ExportDocument (..)
    , ExportError (..)
    )
where

import Data.Text (Text)
import Data.Time.Calendar (Day)

import Domain.Book.Account (AccountId, SubaccountId)
import Domain.Master.Counterparty (CounterpartyId)
import Domain.Reporting (ReportId)


data ExportFormat = ExportCsv | ExportJson | ExportText | ExportHledgerFormat | ExportBeancountFormat
    deriving stock (Eq, Show)


-- | 出力範囲（FR-EXP-005）。日付は会計日で、両端を含む。科目はその子孫も含む。
data ExportScope = ExportScope {
    scopeFrom :: Maybe Day
    , scopeTo :: Maybe Day
    , scopeAccount :: Maybe AccountId
    , scopeCounterparty :: Maybe CounterpartyId
    }
    deriving stock (Eq, Show)


emptyExportScope :: ExportScope
emptyExportScope = ExportScope Nothing Nothing Nothing Nothing


-- | 外部形式の制約で出力されない情報（FR-EXP-006）。符号は言語によらない。
data ExportOmission
    = OmissionDecisionRationale
    | OmissionRelations
    | OmissionEvidenceOriginals
    | OmissionFigureContributions
    | OmissionOtherAggregates
    | OmissionRecordDetails
    | OmissionHledgerDetails
    | OmissionAdvisorMapping
    | -- | 証憑の原本の保存先（封をした所在・保管者）。帳簿全体の出力にも含めない
      OmissionStorageLocations
    | OmissionOriginalErasure
    | -- | 出し方を決めていない帳簿の状態の欄（足した集約を黙って出さない）
      OmissionUnclassifiedAggregates
    | -- | 出した集約の中で、出し方を決めていない記録の型・欄（'Query.Export.Classification'）
      OmissionUnclassifiedFields
    | -- | 認証の材料（パスキーの署名・公開鍵、招待の秘密のハッシュ）
      OmissionAuthenticationMaterial
    deriving stock (Eq, Ord, Show)


omissionCode :: ExportOmission -> Text
omissionCode = \case
    OmissionDecisionRationale -> "decision-rationale"
    OmissionRelations -> "relations"
    OmissionEvidenceOriginals -> "evidence-originals"
    OmissionFigureContributions -> "figure-contributions"
    OmissionOtherAggregates -> "other-aggregates"
    OmissionRecordDetails -> "record-details"
    OmissionHledgerDetails -> "hledger-details"
    OmissionAdvisorMapping -> "advisor-field-mapping"
    OmissionStorageLocations -> "storage-locations"
    OmissionOriginalErasure -> "original-erasure-attestations"
    OmissionUnclassifiedAggregates -> "unclassified-aggregates"
    OmissionUnclassifiedFields -> "unclassified-fields"
    OmissionAuthenticationMaterial -> "authentication-material"


-- | 符号化前の値。金額は 'ValueText' の 10 進文字列、件数と明細番号だけが整数。
data ExportValue
    = ValueText Text
    | ValueInteger Integer
    | ValueBool Bool
    | ValueNull
    | ValueList [ExportValue]
    | ValueObject [(Text, ExportValue)]
    deriving stock (Eq, Show)


-- | 表：機械可読な列キーと、人間向けの日本語列名（金額は単位付き）を持つ。
data ExportTable = ExportTable {
    tableColumns :: [Text]
    , tableHeaders :: [Text]
    , tableRows :: [[ExportValue]]
    }
    deriving stock (Eq, Show)


data ExportDocument = ExportDocument {
    documentKind :: Text
    , documentFormat :: ExportFormat
    , documentTable :: Maybe ExportTable
    , documentJson :: Maybe ExportValue
    , documentText :: Maybe Text
    , documentRows :: Maybe Int
    -- ^ 書き出した記録の件数（仕訳の明細・報告の行・hledger の取引・相談用の数字）。複数の節からなる文書（全件・調査向け・辿り）は 'Nothing'
    , documentOmissions :: [ExportOmission]
    }
    deriving stock (Eq, Show)


data ExportError
    = UnsupportedExportFormat ExportFormat
    | NoFinalizedReport
    | UnknownExportReport ReportId
    | ReportNotInScope ReportId
    | UnknownExportAccount AccountId
    | UnknownExportCounterparty CounterpartyId
    | UnknownExportSubaccount SubaccountId
    | UnsupportedExportScope
    deriving stock (Eq, Show)
