{- | 読み取りモデル：外部形式への出力（設計書 10.4、FR-EXP-001〜006・FR-INT-003）。

仕訳・確定報告・追跡情報・帳簿全体の現在状態を、符号化前の構造化された値として返す。
CSV・JSON・テキストへの符号化とファイルへの書込は基盤層（'Infrastructure.ExportFile'）が担い、
利用者への文言（平文であること、正本でないこと、欠落の明示）は
プレゼンテーション層がカタログから引く。金額は最小通貨単位の 10 進文字列で表し、
浮動小数点数にも、精度を失う JSON 数値にもしない（DEC-004）。

識別子は短縮形式でなく正式な UUID で出す（外部で突き合わせられるように）。
証憑の原本と所在はどの出力にも含めず、欠落として明示する。
-}
module Query.Export
    ( ExportFormat (..)
    , ExportScope (..)
    , emptyExportScope
    , ExportOmission (..)
    , omissionCode
    , ExportValue (..)
    , ExportTable (..)
    , ExportDocument (..)
    , ExportError (..)
    , journalExport
    , reportExport
    , traceExport
    , allExport
    , AggregateExport (..)
    , recordValue
    , aggregateClassification
    , inspectionExport
    , hledgerExport
    , beancountExport
    , AdvisorDocument (..)
    , advisorDocumentCode
    , parseAdvisorDocument
    , advisorExport
    , statementTables
    , accountWithDescendants
    , needsReviewItems
    )
where

import Control.Applicative ((<|>))
import Data.ByteString (ByteString)
import Data.Containers.ListUtils (nubOrd)
import Data.Data
    ( Data
    , constrFields
    , dataTypeConstrs
    , dataTypeName
    , dataTypeOf
    , gmapQ
    , isAlgType
    , showConstr
    , toConstr
    )
import Data.Foldable (toList)
import Data.List (partition, sortOn)
import Data.Map.Strict (Map)
import Data.Maybe (fromMaybe, isJust, isNothing, mapMaybe)
import Data.Ratio (denominator, numerator)
import Data.Set (Set)
import Data.Text (Text)
import Data.Time.Calendar (Day, toGregorian)
import Data.Time.Clock (UTCTime)
import Data.Time.Format.ISO8601 (iso8601Show)
import Data.Typeable (cast)
import Data.UUID.Types (UUID)

import Data.ByteString.Builder qualified as Builder
import Data.ByteString.Lazy qualified as LBS
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.UUID.Types qualified as UUID

import Domain.Actor (subjectNameIn)
import Domain.Asset (allResources)
import Domain.Book
    ( BookState
    , bookActors
    , bookAssets
    , bookChart
    , bookClearing
    , bookContracts
    , bookCounterparties
    , bookDecisions
    , bookEvidence
    , bookIdentity
    , bookLedger
    , bookLegalRules
    , bookManagement
    , bookMembership
    , bookOffices
    , bookPreservation
    , bookReconciliation
    , bookReports
    , bookStorage
    , bookTax
    , bookTaxpayer
    )
import Domain.Book.Account
    ( Account
    , AccountId
    , AccountType (Asset, Equity, Income, Liability)
    , Side (..)
    , SubaccountId
    , accountId
    , accountType
    , code
    , contra
    , deriveNormalSide
    , findAccount
    , findAllAccounts
    , findSubaccount
    , name
    , openItem
    , parent
    , postable
    , reconcilable
    , status
    , subaccountCode
    , subaccountId
    , subaccountName
    , subaccountRequirement
    , subaccountStatus
    , subaccountsOf
    )
import Domain.Book.Settings
    ( BookInput (..)
    , Entity (..)
    , bookContents
    , bookId
    )
import Domain.Clearing (findAllClearings)
import Domain.Contract (findAllContracts)
import Domain.Decision
    ( AccountingDecision
    , Calculation (..)
    , DecisionId
    , DecisionInput (..)
    , DecisionKind (Estimate, Measurement, NonRecognition, Recognition, Settlement)
    , DecisionReason (..)
    , DecisionStatus
    , allDecisions
    , decisionBasedOn
    , decisionId
    , decisionInput
    , decisionPolicy
    , decisionReason
    , decisionStatus
    , findDecision
    )
import Domain.Evidence
    ( DocumentFields (..)
    , Evidence
    , FieldReading (..)
    , LinkStatus (..)
    , artifactId
    , artifactMediaType
    , artifactOriginalName
    , artifactSize
    , contentHash
    , documentKindCode
    , evidenceCounterparty
    , evidenceId
    , evidenceKind
    , evidenceStatus
    , findAllEvidence
    , findAllLinks
    , linkStatus
    , linkSubject
    , linkedEvidence
    , originalArtifact
    , readField
    )
import Domain.Ledger.Journal
    ( EntryId
    , EntryKind (..)
    , EntryStatus (..)
    , JournalEntry
    , JournalLine
    , Origin (..)
    , PostingKey (..)
    , accountingDate
    , description
    , entryId
    , entryKind
    , entryStatus
    , findDraftEntries
    , findPostedEntries
    , journalLines
    , lineAccount
    , lineAmount
    , lineCounterparty
    , lineDueDate
    , lineMemo
    , lineNo
    , lineResource
    , lineSide
    , lineSubaccount
    , origin
    , postingKey
    , reversedBy
    )
import Domain.LegalRule
    ( Condition (..)
    , EffectivePeriod (..)
    , LegalRule (..)
    , LegalRuleRef (..)
    , ReviewStatus (PrimarySourceChecked)
    , Source (..)
    , TaxpayerType (..)
    , adoptedRuleSets
    , ruleIdText
    , ruleSetRules
    , ruleSetVersionText
    , ruleVersionNumber
    )
import Domain.Management
    ( departmentContent
    , departmentName
    , effectiveTags
    , findDepartment
    )
import Domain.Management.Tags
    ( LineTags (..)
    , LineTax (..)
    , Occurrence (..)
    , TaxTreatment
    , taxAmountOf
    )
import Domain.Master.Counterparty
    ( CounterpartyId
    , CounterpartyInput (..)
    , counterpartyContent
    , counterpartyId
    , counterpartyStatus
    , findAllCounterparties
    , findCounterparty
    , registrationNumberText
    )
import Domain.Master.Office
    ( OfficeAddress (..)
    , OfficeInput (..)
    , closedOn
    , findAllOffices
    , isPrimary
    , officeContent
    , officeId
    )
import Domain.Membership (findAllMembers)
import Domain.Policy (Treatment (..))
import Domain.Preservation
    ( Classification (..)
    , ComplianceAssessment (..)
    , ComplianceResult (..)
    , ObligationInput (..)
    , ObligationStatus (..)
    , PracticeDeclaration (..)
    , PreservationObligation
    , PreservationRecord (..)
    , RetentionRecord (..)
    , allClassifications
    , allComplianceAssessments
    , allDeclarations
    , allObligations
    , allPreservationRecords
    , complianceId
    , obligationCategory
    , obligationEvidence
    , obligationId
    , obligationInput
    , obligationPeriod
    , obligationRetention
    , obligationStatus
    )
import Domain.Preservation.Retention
    ( RetentionComponent (..)
    , RetentionResult (..)
    )
import Domain.Reconciliation (allReconciliations)
import Domain.Reporting
    ( Figure
    , FinalizedReport
    , ReportBasis (..)
    , ReportId
    , ReportKind (..)
    , ReportRange (..)
    , ReportSpec (..)
    , ReportStatus (..)
    , allContributions
    , allReports
    , approvedOn
    , figureAccount
    , figureAmount
    , figureChildren
    , figureCredit
    , figureDebit
    , figureEffects
    , figureKey
    , figureLabel
    , finalizedDigest
    , finalizedEdition
    , finalizedId
    , finalizedSpec
    , finalizedStatement
    , findReport
    , issuances
    , reportNotes
    , reportTitle
    , statementCurrency
    , statementFigures
    , statementLimitations
    , statementPolicies
    , statementStatus
    )
import Domain.Shared.DateRange (rangeEnd, rangeStart)
import Domain.Shared.Digest (digestAlgorithm, digestHex)
import Domain.Shared.Id (Id (..), Kind (..), LineId (..), displayId, displayPolicyRef)
import Domain.Shared.Money (Money (..), RoundingResult (..), currency, minor, toMoney)
import Domain.Shared.Reason (reasonToText)
import Domain.Shared.Ref (EntityRef (..), displayRef)
import Domain.Storage
    ( Availability (..)
    , LocationInput (..)
    , Observation (..)
    , ProviderType (..)
    , SealedLocator (..)
    , StorageLocation
    , Verification (..)
    , VerificationKind (..)
    , VerificationResult (..)
    , currentObservation
    , findLocationsOf
    , findStorage
    , lastVerifiedAt
    , locationId
    , locationInput
    , locationVerifications
    , providerType
    , storageInput
    )
import Domain.Tax
    ( DeductionEligibility (..)
    , TaxAssessment
    , TaxAssessmentInput (..)
    , TaxAssessmentStatus (..)
    , TaxBasis (..)
    , TaxCategory (..)
    , allRegistrationChecks
    , allTaxAssessments
    , needsReview
    , taxAssessmentBasis
    , taxAssessmentCalculation
    , taxAssessmentDeduction
    , taxAssessmentDeductionRules
    , taxAssessmentEvaluatedAt
    , taxAssessmentId
    , taxAssessmentInput
    , taxAssessmentOpenConditions
    , taxAssessmentRegistration
    , taxAssessmentRules
    , taxAssessmentStatus
    )
import Domain.Tax.Registration
    ( RegistrationCheck (..)
    , RegistrationStanding (..)
    , RegistrationStatus (..)
    )
import Domain.Taxpayer
    ( Filing (..)
    , InvoiceRegistration (..)
    , PeriodProfile (..)
    , ProfileRecord (..)
    , TaxPeriodId
    , TaxPeriodMethod (..)
    , Taxpayer
    , TaxpayerInput (..)
    , currentProfiles
    , findProfileOn
    , findTaxpayer
    , methodHistory
    , profileHistory
    , selectedMethod
    , taxPeriodText
    , taxpayerContent
    , taxpayerId
    )
import Query.ExportClassification (FieldExport (..), recordClassification)
import Query.FilingForm
    ( FilingForm (..)
    , FormField
    , coversYear
    , fieldBasis
    , fieldLabel
    , findFormField
    )
import Query.Traceability
    ( Edge (..)
    , FigureRef (..)
    , Gap (..)
    , NodeKind (..)
    , NodeLabel (..)
    , NodeRef (..)
    , NodeStatus (..)
    , NodeSummary (..)
    , RelationKind (..)
    , TraceProjection
    , TxRef (..)
    , projectionEdges
    , projectionNodes
    )

import Domain.Book.Account qualified as Account
import Domain.Decision qualified as Decision
import Domain.Evidence qualified as Evidence
import Domain.LegalRule qualified as LegalRule
import Domain.Management.Tags qualified as Tags
import Domain.Master.Counterparty qualified as Counterparty
import Domain.Master.Office qualified as Office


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
    | -- | 出し方を決めていない帳簿の状態の欄（足した集約を黙って出さない）
      OmissionUnclassifiedAggregates
    | -- | 出した集約の中で、出し方を決めていない記録の型・欄（'Query.ExportClassification'）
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


-- 値の組み立て ---------------------------------------------------------------

text :: Text -> ExportValue
text = ValueText


integer :: Integer -> ExportValue
integer = ValueInteger


maybeText :: Maybe Text -> ExportValue
maybeText = maybe ValueNull ValueText


idText :: Id k -> Text
idText (Id uuid) = UUID.toText uuid


dayText :: Day -> Text
dayText = T.show


timeText :: UTCTime -> Text
timeText = T.pack . iso8601Show


maybeDay :: Maybe Day -> ExportValue
maybeDay = maybeText . fmap dayText


moneyMinor :: Money -> Text
moneyMinor = T.show . minor


currencyText :: Money -> Text
currencyText = T.show . currency


inRange :: ExportScope -> Day -> Bool
inRange scope day =
    all (<= day) (scopeFrom scope) && all (day <=) (scopeTo scope)


scopeValue :: ExportScope -> ExportValue
scopeValue scope =
    ValueObject
        [ ("from", maybeDay (scopeFrom scope))
        , ("to", maybeDay (scopeTo scope))
        , ("account_id", maybeText (idText <$> scopeAccount scope))
        , ("counterparty_id", maybeText (idText <$> scopeCounterparty scope))
        ]


-- | JSON の封筒（FR-INT-003：写しであり正本でないこと、暗号化されないこと）。
envelope :: Text -> ExportScope -> [ExportOmission] -> [(Text, ExportValue)] -> ExportValue
envelope kind scope omissions fields =
    ValueObject
        ( [ ("format", text "owl-export/1")
          , ("kind", text kind)
          , ("copy_not_original", ValueBool True)
          , ("encrypted", ValueBool False)
          , ("scope", scopeValue scope)
          , ("omissions", ValueList (map (text . omissionCode) omissions))
          ]
            <> fields
        )


-- | 表のセル：入れ子は @;@ でつなぎ、欠けた値は空にする（CSV の列は固定）。
cellOf :: ExportValue -> ExportValue
cellOf = \case
    ValueList values -> ValueText (T.intercalate ";" (map cellText values))
    ValueObject _ -> ValueText ""
    ValueNull -> ValueText ""
    value -> value
    where
        cellText = \case
            ValueText value -> value
            ValueInteger value -> T.show value
            ValueBool value -> if value then "true" else "false"
            _ -> ""


tableOf :: [(Text, Text)] -> [ExportValue] -> ExportTable
tableOf columns rows =
    ExportTable
        (map fst columns)
        (map snd columns)
        [[cellOf (fieldOf column row) | column <- map fst columns] | row <- rows]
    where
        fieldOf column = \case
            ValueObject pairs -> fromMaybe ValueNull (lookup column pairs)
            _ -> ValueNull


-- | 科目とその子孫（科目フィルタは集計科目で絞れるようにする）。
accountWithDescendants :: BookState -> AccountId -> Set AccountId
accountWithDescendants state root = go (Set.singleton root) [root]
    where
        children =
            Map.fromListWith
                (<>)
                [ (p, [accountId account])
                | account <- findAllAccounts (bookChart state)
                , Just p <- [parent account]
                ]
        go seen [] = seen
        go seen (next : rest) =
            let
                fresh = [child | child <- Map.findWithDefault [] next children, Set.notMember child seen]
            in
                go (foldr Set.insert seen fresh) (rest <> fresh)


-- 仕訳（FR-EXP-002） ---------------------------------------------------------

journalColumns :: [(Text, Text)]
journalColumns =
    [ ("accounting_date", "会計日")
    , ("journal_id", "仕訳ID")
    , ("line_no", "明細番号")
    , ("entry_status_label", "仕訳状態")
    , ("entry_kind_label", "仕訳区分")
    , ("account_code", "勘定科目コード")
    , ("account_name", "勘定科目名")
    , ("subaccount_code", "補助科目コード")
    , ("subaccount_name", "補助科目名")
    , ("side_label", "貸借区分")
    , ("debit_amount_yen", "借方金額（円）")
    , ("credit_amount_yen", "貸方金額（円）")
    , ("amount_minor", "金額（円）")
    , ("currency", "通貨")
    , ("tax_treatment_label", "消費税区分")
    , ("tax_inclusive_label", "税込・税抜")
    , ("tax_amount_yen", "消費税額（円）")
    , ("description", "摘要")
    , ("counterparty_name", "取引先名")
    , ("department_name", "部門名")
    , ("due_date", "支払・回収期日")
    , ("memo", "メモ")
    , ("evidence_file_names", "証憑ファイル名")
    , ("evidence_ids", "証憑ID")
    , ("decision_ids", "判断ID")
    , ("fact_ids", "事実ID")
    , ("needs_review_label", "要確認")
    , ("needs_review_reason", "要確認理由")
    , ("basis", "根拠")
    , ("derivation", "導出方法")
    , ("account_id", "勘定科目ID")
    , ("subaccount_id", "補助科目ID")
    , ("counterparty_id", "取引先ID")
    , ("department_id", "部門ID")
    , ("resource_id", "資産ID")
    , ("origin_kind", "由来区分")
    , ("related_entry_id", "関連仕訳ID")
    , ("reversed_by_id", "取消仕訳ID")
    ]


journalExport :: ExportFormat -> ExportScope -> BookState -> Either ExportError ExportDocument
journalExport format scope state = case format of
    ExportText -> Left (UnsupportedExportFormat ExportText)
    _ -> do
        rows <- journalRows scope state
        let
            omissions = case format of
                ExportCsv -> [OmissionDecisionRationale, OmissionRelations, OmissionEvidenceOriginals]
                _ -> [OmissionRelations, OmissionEvidenceOriginals]
        pure
            ExportDocument {
                documentKind = "journal"
                , documentFormat = format
                , documentTable = case format of
                    ExportCsv -> Just (tableOf journalColumns rows)
                    _ -> Nothing
                , documentJson = case format of
                    ExportJson -> Just (envelope "journal" scope omissions [("rows", ValueList rows)])
                    _ -> Nothing
                , documentText = Nothing
                , documentRows = Just (length rows)
                , documentOmissions = omissions
                }


journalRows :: ExportScope -> BookState -> Either ExportError [ExportValue]
journalRows scope state =
    concat <$> traverse entryRows entries
    where
        entries =
            sortOn
                (\entry -> (accountingDate entry, entryId entry))
                [ entry
                | entry <- findPostedEntries (bookLedger state) <> findDraftEntries (bookLedger state)
                , inRange scope (accountingDate entry)
                ]
        accounts = case scopeAccount scope of
            Nothing -> Nothing
            Just root -> Just (accountWithDescendants state root)
        evidenceBySubject =
            Map.fromListWith
                (<>)
                [ (linkSubject link, [linkedEvidence link])
                | link <- findAllLinks (bookEvidence state)
                , linkStatus link == Linked
                ]
        entryRows entry =
            traverse
                (lineRow entry decisions facts)
                (filter wanted (journalLines entry))
            where
                decisions = originDecisions (origin entry)
                facts = originFacts state decisions
        wanted line =
            all (Set.member (lineAccount line)) accounts
                && all (== lineCounterparty line) (Just <$> scopeCounterparty scope)
        lineRow entry decisions facts line = do
            account <-
                maybe
                    (Left (UnknownExportAccount (lineAccount line)))
                    Right
                    (findAccount (lineAccount line) (bookChart state))
            subaccount <- case lineSubaccount line of
                Nothing -> Right Nothing
                Just subId ->
                    maybe
                        (Left (UnknownExportSubaccount subId))
                        (Right . Just)
                        (findSubaccount (lineAccount line) subId (bookChart state))
            counterparty <- case lineCounterparty line of
                Nothing -> Right Nothing
                Just counterpartyId' ->
                    maybe
                        (Left (UnknownExportCounterparty counterpartyId'))
                        (Right . Just)
                        (findCounterparty counterpartyId' (bookCounterparties state))
            let
                amount = toMoney (lineAmount line)
                evidence =
                    originEvidence evidenceBySubject entry line decisions facts
                tags = effectiveTags (bookManagement state) entry line
                tax = tagTax tags
                departmentLabel =
                    departmentName . departmentContent
                        <$> (tagDepartment tags >>= flip findDepartment (bookManagement state))
                reviewReasons =
                    ["下書きのため未確定" | entryStatus entry == Draft]
                        <> ["証憑が関連付けられていない" | null evidence]
                        <> [ "消費税区分が未記録"
                           | isNothing tax
                           , accountType account `elem` [Income, Account.Expense]
                           ]
            pure
                ( ValueObject
                    [ ("journal_id", text (idText (entryId entry)))
                    , ("line_no", integer (fromIntegral (lineNo line)))
                    , ("accounting_date", text (dayText (accountingDate entry)))
                    , ("entry_status", text (entryStatusCode (entryStatus entry)))
                    , ("entry_kind", text (entryKindCode (entryKind entry)))
                    , ("account_id", text (idText (lineAccount line)))
                    , ("account_code", text (code account))
                    , ("account_name", text (name account))
                    , ("subaccount_id", maybeText (idText <$> lineSubaccount line))
                    , ("subaccount_code", maybeText (subaccountCode <$> subaccount))
                    , ("subaccount_name", maybeText (subaccountName <$> subaccount))
                    , ("side", text (sideCode (lineSide line)))
                    , ("amount_minor", text (moneyMinor amount))
                    , ("currency", text (currencyText amount))
                    , ("description", text (description entry))
                    , ("counterparty_id", maybeText (idText <$> lineCounterparty line))
                    ,
                        ( "counterparty_name"
                        , maybeText (counterpartyName . counterpartyContent <$> counterparty)
                        )
                    , ("due_date", maybeDay (lineDueDate line))
                    , ("memo", maybeText (lineMemo line))
                    , ("resource_id", maybeText (idText <$> lineResource line))
                    , ("origin_kind", text (originKindCode (origin entry)))
                    , ("related_entry_id", maybeText (idText <$> originRelated (origin entry)))
                    , ("reversed_by_id", maybeText (idText <$> reversedBy entry))
                    , ("posting_key", maybeText (postingKeyText <$> postingKey entry))
                    , ("decision_ids", ValueList (map (text . idText) decisions))
                    , ("fact_ids", ValueList (map (text . idText) facts))
                    , ("evidence_ids", ValueList (map (text . idText) evidence))
                    ,
                        ( "decisions"
                        , ValueList
                            ( mapMaybe
                                (\decision -> decisionValue <$> findDecision decision (bookDecisions state))
                                decisions
                            )
                        )
                    , ("side_label", text (sideLabel (lineSide line)))
                    , ("entry_status_label", text (entryStatusLabel (entryStatus entry)))
                    , ("entry_kind_label", text (entryKindLabel (entryKind entry)))
                    ,
                        ( "debit_amount_yen"
                        , if lineSide line == Debit then text (moneyMinor amount) else text ""
                        )
                    ,
                        ( "credit_amount_yen"
                        , if lineSide line == Credit then text (moneyMinor amount) else text ""
                        )
                    , ("tax_treatment", maybeText (taxTreatmentCode . lineTaxTreatment <$> tax))
                    ,
                        ( "tax_treatment_label"
                        , maybeText (taxTreatmentLabel . lineTaxTreatment <$> tax)
                        )
                    ,
                        ( "tax_inclusive_label"
                        , maybeText
                            ((\inclusive -> if inclusive then "税込" else "税抜") . lineTaxInclusive <$> tax)
                        )
                    ,
                        ( "tax_amount_yen"
                        , maybeText
                            ( T.show
                                . (`taxAmountOf` minor amount)
                                <$> tax
                            )
                        )
                    , ("department_id", maybeText (idText <$> tagDepartment tags))
                    , ("department_name", maybeText departmentLabel)
                    ,
                        ( "evidence_file_names"
                        , ValueList
                            [ text (artifactOriginalName (originalArtifact e))
                            | evidenceId' <- evidence
                            , Just e <- [findEvidenceIn state evidenceId']
                            ]
                        )
                    , ("needs_review", ValueBool (not (null reviewReasons)))
                    ,
                        ( "needs_review_label"
                        , text (if null reviewReasons then "なし" else "要確認")
                        )
                    , ("needs_review_reason", text (T.intercalate "、" reviewReasons))
                    ,
                        ( "basis"
                        , text
                            ( T.intercalate
                                "；"
                                ( [ "判断：" <> decisionReasonText d
                                  | decision <- decisions
                                  , Just d <- [findDecision decision (bookDecisions state)]
                                  ]
                                    <> [ "証憑：" <> artifactOriginalName (originalArtifact e)
                                       | evidenceId' <- evidence
                                       , Just e <- [findEvidenceIn state evidenceId']
                                       ]
                                )
                            )
                        )
                    ,
                        ( "derivation"
                        , text "仕訳明細をそのまま出力。借方金額は貸借区分が借方の明細金額、貸方金額は貸方の明細金額。消費税額は明細に記録があればその額、なければ税率から導出（円未満四捨五入）"
                        )
                    ]
                )
        postingKeyText (PostingKey key) = key


entryStatusCode :: EntryStatus -> Text
entryStatusCode = \case
    Draft -> "draft"
    Posted -> "posted"


entryKindCode :: EntryKind -> Text
entryKindCode = \case
    Regular -> "regular"
    Opening -> "opening"
    ClosingAdjustment -> "closing-adjustment"
    Reversal -> "reversal"


sideCode :: Side -> Text
sideCode = \case
    Debit -> "debit"
    Credit -> "credit"


sideLabel :: Side -> Text
sideLabel = \case
    Debit -> "借方"
    Credit -> "貸方"


entryStatusLabel :: EntryStatus -> Text
entryStatusLabel = \case
    Draft -> "下書き"
    Posted -> "確定"


entryKindLabel :: EntryKind -> Text
entryKindLabel = \case
    Regular -> "通常"
    Opening -> "期首"
    ClosingAdjustment -> "決算整理"
    Reversal -> "取消"


taxTreatmentCode :: TaxTreatment -> Text
taxTreatmentCode = \case
    Tags.Taxable10 -> "taxable-10"
    Tags.Taxable8 -> "taxable-8"
    Tags.NonTaxable -> "non-taxable"
    Tags.NotSubjectToTax -> "not-subject-to-tax"
    Tags.ExportExempt -> "export-exempt"


taxTreatmentLabel :: TaxTreatment -> Text
taxTreatmentLabel = \case
    Tags.Taxable10 -> "課税10%"
    Tags.Taxable8 -> "課税8%（軽減税率）"
    Tags.NonTaxable -> "非課税"
    Tags.NotSubjectToTax -> "不課税"
    Tags.ExportExempt -> "輸出免税"


findEvidenceIn :: BookState -> Evidence.EvidenceId -> Maybe Evidence
findEvidenceIn state evidenceId' =
    case [e | e <- findAllEvidence (bookEvidence state), evidenceId e == evidenceId'] of
        e : _ -> Just e
        [] -> Nothing


originKindCode :: Origin -> Text
originKindCode = \case
    FromDecisions _ -> "decisions"
    Manual _ -> "manual"
    ReversalOf _ _ -> "reversal"
    CorrectionOf _ _ _ -> "correction"
    AdjustmentOf _ _ -> "adjustment"
    OpeningBalance _ -> "opening-balance"
    FromRecurrence _ -> "recurrence"
    ScheduledReversalOf _ -> "scheduled-reversal"
    FromAllocation _ _ -> "allocation"
    FromSchedule _ _ -> "schedule"


originRelated :: Origin -> Maybe EntryId
originRelated = \case
    ReversalOf entry _ -> Just entry
    CorrectionOf entry _ _ -> Just entry
    AdjustmentOf entry _ -> Just entry
    ScheduledReversalOf entry -> Just entry
    _ -> Nothing


originDecisions :: Origin -> [DecisionId]
originDecisions = \case
    FromDecisions decisions -> toList decisions
    CorrectionOf _ _ decisions -> toList decisions
    AdjustmentOf _ decisions -> toList decisions
    _ -> []


-- | 判断の根拠の事実（判断が記録した版の対象と、対象に挙げた事実）。
originFacts :: BookState -> [DecisionId] -> [Id 'KFact]
originFacts state decisions =
    Set.toList . Set.fromList $
        concat
            [ Map.keys (decisionBasedOn decision)
                <> [fact | RefFact fact <- toList (inputSubjects (decisionInput decision))]
            | decisionId' <- decisions
            , Just decision <- [findDecision decisionId' (bookDecisions state)]
            ]


-- | 仕訳・明細・判断・事実に有効に関連付けられた証憑（原本は含めない）。
originEvidence
    :: Map EntityRef [Evidence.EvidenceId]
    -> JournalEntry
    -> JournalLine
    -> [DecisionId]
    -> [Id 'KFact]
    -> [Evidence.EvidenceId]
originEvidence evidenceBySubject entry line decisions facts =
    Set.toList . Set.fromList $
        concatMap
            (\subject -> Map.findWithDefault [] subject evidenceBySubject)
            subjects
    where
        subjects =
            [ RefJournal (entryId entry)
            , RefLine (LineId (entryId entry) (lineNo line))
            ]
                <> map RefDecision decisions
                <> map RefFact facts


{- | 利用者が書いた判断の理由。方針の定型の処理なら null（方針と処理は "policy"・"treatment" に示す）。
書き出しは言語に依らない値なので、定型の処理の説明の文を作らない。
-}
statedReasonValue :: AccountingDecision -> ExportValue
statedReasonValue decision = case decisionReason decision of
    StatedReason reason -> text (reasonToText reason)
    PolicyRoutine -> ValueNull


-- | 相談用の資料（日本語だけ）の判断の根拠。定型の処理は方針と処理の符号で示す。
decisionReasonText :: AccountingDecision -> Text
decisionReasonText decision = case decisionReason decision of
    StatedReason reason -> reasonToText reason
    PolicyRoutine ->
        maybe "" ((<> " の定型の処理：") . displayPolicyRef) (decisionPolicy decision)
            <> treatmentCode (inputTreatment (decisionInput decision))


decisionValue :: AccountingDecision -> ExportValue
decisionValue decision =
    ValueObject
        [ ("id", text (idText (decisionId decision)))
        , ("kind", text (decisionKindCode (inputKind input)))
        , ("treatment", text (treatmentCode (inputTreatment input)))
        , ("policy", maybeText (displayPolicyRef <$> decisionPolicy decision))
        , ("reason", statedReasonValue decision)
        , ("decided_on", text (dayText (inputDecidedOn input)))
        , ("effective_on", text (dayText (inputEffectiveOn input)))
        , ("status", text (decisionStatusCode (decisionStatus decision)))
        ]
    where
        input = decisionInput decision


decisionKindCode :: DecisionKind -> Text
decisionKindCode = \case
    Recognition -> "recognition"
    NonRecognition -> "non-recognition"
    Measurement -> "measurement"
    Decision.Classification -> "classification"
    Estimate -> "estimate"
    Settlement -> "settlement"


treatmentCode :: Treatment -> Text
treatmentCode = \case
    OtherTreatment other -> "other:" <> other
    treatment -> T.toLower (T.pack (show treatment))


decisionStatusCode :: DecisionStatus -> Text
decisionStatusCode = \case
    Decision.Proposed -> "proposed"
    Decision.Confirmed -> "confirmed"
    Decision.Superseded _ _ -> "superseded"
    Decision.Withdrawn _ -> "withdrawn"


-- 財務情報（FR-EXP-003） -----------------------------------------------------

reportColumns :: [(Text, Text)]
reportColumns =
    [ ("report_title", "報告書名")
    , ("report_kind_label", "報告書区分")
    , ("report_status_label", "報告書状態")
    , ("range_from", "対象期間開始日")
    , ("range_to", "対象期間終了日")
    , ("label", "表示項目")
    , ("account_code", "勘定科目コード")
    , ("normal_side_label", "通常残高側")
    , ("amount_minor", "金額（円）")
    , ("debit_minor", "借方合計（円）")
    , ("credit_minor", "貸方合計（円）")
    , ("currency", "通貨")
    , ("depth", "階層")
    , ("needs_review_label", "要確認")
    , ("needs_review_reason", "要確認理由")
    , ("basis", "根拠")
    , ("derivation", "導出方法")
    , ("report_id", "報告書ID")
    , ("figure_key", "表示項目キー")
    , ("parent_key", "親項目キー")
    , ("account_id", "勘定科目ID")
    , ("effect_decision_ids", "影響した判断ID")
    ]


reportExport
    :: ExportFormat
    -> ExportScope
    -> Maybe ReportId
    -> BookState
    -> Either ExportError ExportDocument
reportExport format scope specified state = do
    reports <- selectedReports scope specified state
    let
        values = map (reportValue scope state) reports
        rows = concatMap figureRowsOf values
        omissions = case format of
            ExportJson -> []
            _ -> [OmissionFigureContributions]
    pure
        ExportDocument {
            documentKind = "report"
            , documentFormat = format
            , documentTable = case format of
                ExportCsv -> Just (tableOf reportColumns rows)
                _ -> Nothing
            , documentJson = case format of
                ExportJson ->
                    Just (envelope "report" scope omissions [("reports", ValueList values)])
                _ -> Nothing
            , documentText = case format of
                ExportText -> Just (reportText reports values)
                _ -> Nothing
            , documentRows = Just (length rows)
            , documentOmissions = omissions
            }
    where
        figureRowsOf = \case
            ValueObject pairs -> case lookup "figures" pairs of
                Just (ValueList figures) -> figures
                _ -> []
            _ -> []


selectedReports
    :: ExportScope -> Maybe ReportId -> BookState -> Either ExportError [FinalizedReport]
selectedReports scope specified state = case specified of
    Just reportId -> case findReport reportId (bookReports state) of
        Nothing -> Left (UnknownExportReport reportId)
        Just report
            | reportInRange scope report -> Right [report]
            | otherwise -> Left (ReportNotInScope reportId)
    Nothing ->
        case filter (reportInRange scope) (allReports (bookReports state)) of
            [] -> Left NoFinalizedReport
            reports -> Right reports


reportInRange :: ExportScope -> FinalizedReport -> Bool
reportInRange scope report = case reportRange (finalizedSpec report) of
    AsOfDay day -> inRange scope day
    During range ->
        all (<= rangeEnd range) (scopeFrom scope)
            && all (rangeStart range <=) (scopeTo scope)


reportKindCode :: ReportKind -> Text
reportKindCode = \case
    TrialBalance -> "trial-balance"
    BalanceSheet -> "balance-sheet"
    IncomeStatement -> "income-statement"


reportKindLabel :: ReportKind -> Text
reportKindLabel = \case
    TrialBalance -> "試算表"
    BalanceSheet -> "貸借対照表"
    IncomeStatement -> "損益計算書"


reportStatusLabel :: ReportStatus -> Text
reportStatusLabel = \case
    Final -> "確定"
    Provisional -> "暫定"
    IncludesDrafts -> "下書き含む"


reportStatusCode :: ReportStatus -> Text
reportStatusCode = \case
    Final -> "final"
    Provisional -> "provisional"
    IncludesDrafts -> "includes-drafts"


reportValue :: ExportScope -> BookState -> FinalizedReport -> ExportValue
reportValue scope state report =
    ValueObject
        [ ("id", text (idText (finalizedId report)))
        , ("title", text (reportTitle edition))
        , ("notes", ValueList (map text (reportNotes edition)))
        , ("kind", text (reportKindCode (reportKind spec)))
        , ("status", text (reportStatusCode (statementStatus statement)))
        , ("basis", text (basisCode (reportBasis spec)))
        , ("range", rangeValue (reportRange spec))
        , ("at_tx", text (idText (reportAt spec)))
        , ("specification_version", integer (specificationVersion spec))
        , ("policies", ValueList (map (text . displayPolicyRef) (statementPolicies statement)))
        , ("limitations", ValueList (map text (statementLimitations statement)))
        , ("currency", text (T.show (statementCurrency statement)))
        , ("approved_on", maybeDay (approvedOn report))
        , ("issuances", integer (fromIntegral (length (issuances report))))
        ,
            ( "digest"
            , ValueObject
                [ ("algorithm", text (digestAlgorithm (finalizedDigest report)))
                , ("hex", text (digestHex (finalizedDigest report)))
                ]
            )
        , ("figures", ValueList figures)
        ]
    where
        spec = finalizedSpec report
        statement = finalizedStatement report
        edition = finalizedEdition report
        figures =
            concatMap
                (flattenFigure wantedAccounts state report Nothing 0)
                (statementFigures statement)
        wantedAccounts =
            accountWithDescendants state <$> scopeAccount scope
        basisCode = \case
            PostedOnly -> "posted-only"
            IncludingDrafts -> "including-drafts"
        rangeValue = \case
            AsOfDay day ->
                ValueObject [("as_of", text (dayText day))]
            During range ->
                ValueObject
                    [ ("from", text (dayText (rangeStart range)))
                    , ("to", text (dayText (rangeEnd range)))
                    ]


-- | 表示行を平らにし、科目フィルタでは一致する行とその祖先だけを残す。
flattenFigure
    :: Maybe (Set AccountId)
    -> BookState
    -> FinalizedReport
    -> Maybe Text
    -> Int
    -> Figure
    -> [ExportValue]
flattenFigure wantedAccounts state report parentKey depth figure
    | not wanted = []
    | otherwise = row : children
    where
        children =
            concatMap
                (flattenFigure wantedAccounts state report (Just (figureKey figure)) (depth + 1))
                (figureChildren figure)
        wanted = case wantedAccounts of
            Nothing -> True
            Just accounts ->
                maybe False (`Set.member` accounts) (figureAccount figure)
                    || not (null children)
        (rangeFrom, rangeTo) = case reportRange (finalizedSpec report) of
            AsOfDay day -> (day, day)
            During range -> (rangeStart range, rangeEnd range)
        account = figureAccount figure >>= \accountId' -> findAccount accountId' (bookChart state)
        row =
            ValueObject
                [ ("report_id", text (idText (finalizedId report)))
                , ("report_title", text (reportTitle (finalizedEdition report)))
                , ("report_kind", text (reportKindCode (reportKind (finalizedSpec report))))
                ,
                    ( "report_status"
                    , text (reportStatusCode (statementStatus (finalizedStatement report)))
                    )
                , ("range_from", text (dayText rangeFrom))
                , ("range_to", text (dayText rangeTo))
                , ("figure_key", text (figureKey figure))
                , ("parent_key", maybeText parentKey)
                , ("depth", integer (fromIntegral depth))
                , ("label", text (figureLabel figure))
                , ("account_id", maybeText (idText <$> figureAccount figure))
                , ("account_code", maybeText (code <$> account))
                , ("amount_minor", text (moneyMinor (figureAmount figure)))
                , ("debit_minor", text (moneyMinor (figureDebit figure)))
                , ("credit_minor", text (moneyMinor (figureCredit figure)))
                , ("currency", text (currencyText (figureAmount figure)))
                ,
                    ( "contribution_line_ids"
                    , ValueList
                        [ text (idText entry <> "/" <> T.show line)
                        | (LineId entry line, _) <- allContributions figure
                        ]
                    )
                ,
                    ( "effect_decision_ids"
                    , ValueList (map (text . idText . fst) (figureEffects figure))
                    )
                , ("report_kind_label", text (reportKindLabel (reportKind (finalizedSpec report))))
                ,
                    ( "report_status_label"
                    , text (reportStatusLabel (statementStatus (finalizedStatement report)))
                    )
                , ("normal_side_label", maybeText (sideLabel . deriveNormalSide <$> account))
                ,
                    ( "needs_review_label"
                    , text
                        ( if statementStatus (finalizedStatement report) == Final
                            then "なし"
                            else "要確認"
                        )
                    )
                ,
                    ( "needs_review_reason"
                    , text
                        ( case statementStatus (finalizedStatement report) of
                            Final -> ""
                            Provisional -> "確定報告ではない（暫定）"
                            IncludesDrafts -> "下書き仕訳を含む"
                        )
                    )
                ,
                    ( "basis"
                    , text
                        ( "構成仕訳明細 "
                            <> T.show (length (allContributions figure))
                            <> "件"
                            <> ( if null (figureEffects figure)
                                    then ""
                                    else "、修正の影響 " <> T.show (length (figureEffects figure)) <> "件"
                               )
                        )
                    )
                ,
                    ( "derivation"
                    , text "金額は通常残高側を正として表示。借方合計・貸方合計は構成仕訳明細の貸借別合計"
                    )
                ]


-- | テキスト形式：ヘッダ（範囲・状態・方針・制約）と表示行（設計書 10.4）。
reportText :: [FinalizedReport] -> [ExportValue] -> Text
reportText reports values =
    T.unlines (concat (zipWith one reports values))
    where
        one report value =
            [ "report: " <> idText (finalizedId report)
            , "title: " <> oneLine (reportTitle (finalizedEdition report))
            , "kind: " <> reportKindCode (reportKind (finalizedSpec report))
            , "status: " <> reportStatusCode (statementStatus (finalizedStatement report))
            , "range: " <> rangeText (reportRange (finalizedSpec report))
            , ( "policies: "
                    <> T.intercalate
                        ", "
                        (map displayPolicyRef (statementPolicies (finalizedStatement report)))
              )
            , "limitations:"
            ]
                <> map
                    (("  - " <>) . oneLine)
                    (statementLimitations (finalizedStatement report))
                <> map figureLine (figuresOf value)
                <> [""]
        figuresOf = \case
            ValueObject pairs -> case lookup "figures" pairs of
                Just (ValueList figures) -> figures
                _ -> []
            _ -> []
        figureLine figure =
            T.replicate (2 * depthOf figure) " "
                <> oneLine (fieldText "label" figure)
                <> " "
                <> fieldText "amount_minor" figure
                <> " "
                <> fieldText "currency" figure
                <> " (debit "
                <> fieldText "debit_minor" figure
                <> ", credit "
                <> fieldText "credit_minor" figure
                <> ")"
        depthOf figure = case fieldOf "depth" figure of
            Just (ValueInteger depth) -> fromIntegral depth
            _ -> 0
        fieldOf key = \case
            ValueObject pairs -> lookup key pairs
            _ -> Nothing
        fieldText key figure = case fieldOf key figure of
            Just (ValueText value) -> value
            _ -> ""
        rangeText = \case
            AsOfDay day -> dayText day
            During range -> dayText (rangeStart range) <> ".." <> dayText (rangeEnd range)
        oneLine = T.unwords . T.words


-- 追跡情報（FR-EXP-004） -----------------------------------------------------

traceExport :: ExportScope -> Maybe NodeRef -> TraceProjection -> ExportDocument
traceExport scope start projection =
    ExportDocument {
        documentKind = "trace"
        , documentFormat = ExportJson
        , documentTable = Nothing
        , documentJson =
            Just
                ( envelope
                    "trace"
                    scope
                    omissions
                    [("nodes", ValueList nodes), ("edges", ValueList edges)]
                )
        , documentText = Nothing
        , documentRows = Nothing
        , documentOmissions = omissions
        }
    where
        omissions = [OmissionEvidenceOriginals, OmissionRecordDetails]
        (nodes, edges) = traceValues scope start projection


traceValues :: ExportScope -> Maybe NodeRef -> TraceProjection -> ([ExportValue], [ExportValue])
traceValues scope start projection = (map nodeValue keptNodes, map edgeValue keptEdges)
    where
        allNodes = Map.elems (projectionNodes projection)
        allEdges = projectionEdges projection
        reachable = case start of
            Nothing -> Set.fromList (map summaryRef allNodes)
            Just root -> reachableFrom root allEdges
        rangedEdges =
            [ edge
            | edge <- allEdges
            , edgeFrom edge `Set.member` reachable
            , edgeTo edge `Set.member` reachable
            , rangeWanted (edgeEffectiveOn edge)
            ]
        rangeWanted = case (scopeFrom scope, scopeTo scope) of
            (Nothing, Nothing) -> const True
            _ -> maybe False (inRange scope)
        keptEdges = rangedEdges
        endpoints =
            Set.fromList (concatMap (\edge -> [edgeFrom edge, edgeTo edge]) keptEdges)
        keptNodes =
            [ summary
            | summary <- allNodes
            , summaryRef summary `Set.member` reachable
            , case (scopeFrom scope, scopeTo scope) of
                (Nothing, Nothing) -> True
                _ ->
                    summaryRef summary `Set.member` endpoints
                        || maybe False (inRange scope) (summaryDate summary)
            ]


reachableFrom :: NodeRef -> [Edge] -> Set NodeRef
reachableFrom root edges = go (Set.singleton root) [root]
    where
        neighbours =
            Map.fromListWith
                (<>)
                (concatMap (\edge -> [(edgeFrom edge, [edgeTo edge]), (edgeTo edge, [edgeFrom edge])]) edges)
        go seen [] = seen
        go seen (next : rest) =
            let
                fresh =
                    [ neighbour
                    | neighbour <- Map.findWithDefault [] next neighbours
                    , Set.notMember neighbour seen
                    ]
            in
                go (foldr Set.insert seen fresh) (rest <> fresh)


nodeRefId :: NodeRef -> Text
nodeRefId = \case
    FigureNode (FigureRef report key) -> idText report <> ":" <> key
    TemplateNodeRef i -> idText i
    EntityNode ref -> case ref of
        RefEvidence i -> idText i
        RefObservation i -> idText i
        RefFact i -> idText i
        RefPolicy policy -> displayPolicyRef policy
        RefAssessment i -> idText i
        RefDecision i -> idText i
        RefJournal i -> idText i
        RefLine (LineId entry line) -> idText entry <> "/" <> T.show line
        RefClearing i -> idText i
        RefReconciliation i -> idText i
        RefResource i -> idText i
        RefImport i -> idText i
        RefAccount i -> idText i
        RefClose i -> idText i
        RefReport i -> idText i
        RefOffice i -> idText i
        RefCounterparty i -> idText i
        RefSubaccount i -> idText i


nodeRefDisplay :: NodeRef -> Text
nodeRefDisplay = \case
    FigureNode (FigureRef report key) -> displayId report <> ":" <> key
    TemplateNodeRef i -> displayId i
    EntityNode ref -> displayRef ref


nodeKindCode :: NodeKind -> Text
nodeKindCode = \case
    EvidenceNode -> "evidence"
    ObservationNode -> "observation"
    FactNode -> "fact"
    PolicyNode -> "policy"
    AssessmentNode -> "assessment"
    DecisionNode -> "decision"
    JournalNode -> "journal"
    LineNode -> "line"
    ClearingNode -> "clearing"
    ReconciliationNode -> "reconciliation"
    ResourceNode -> "resource"
    ImportNode -> "import"
    AccountNode -> "account"
    CloseNode -> "close"
    ReportNode -> "report"
    FigureNodeKind -> "figure"
    OfficeNode -> "office"
    CounterpartyNode -> "counterparty"
    SubaccountNode -> "subaccount"
    TemplateNode -> "template"


relationCode :: RelationKind -> Text
relationCode = \case
    EvidencedBy -> "evidenced-by"
    ObservedFrom -> "observed-from"
    Identifies -> "identifies"
    DuplicateOf -> "duplicate-of"
    DerivedFrom -> "derived-from"
    Recognizes -> "recognizes"
    Measures -> "measures"
    Settles -> "settles"
    Returns -> "returns"
    Refunds -> "refunds"
    RelatedTo -> "related-to"
    Modifies -> "modifies"
    Allocates -> "allocates"
    Clears -> "clears"
    ReconcilesWith -> "reconciles-with"
    Reverses -> "reverses"
    TakesBack -> "takes-back"
    Corrects -> "corrects"
    Supersedes -> "supersedes"
    ContributesTo -> "contributes-to"
    AppliesPolicy -> "applies-policy"
    BelongsTo -> "belongs-to"
    PostsTo -> "posts-to"


-- | 節点の名前。判断は種類と処理の符号（言語に依らない値）。
labelText :: NodeLabel -> Text
labelText = \case
    NamedLabel label -> label
    DecisionLabel kind treatment -> decisionKindCode kind <> " " <> treatmentCode treatment


nodeValue :: NodeSummary -> ExportValue
nodeValue summary =
    ValueObject
        [ ("id", text (nodeRefId (summaryRef summary)))
        , ("display_id", text (nodeRefDisplay (summaryRef summary)))
        , ("kind", text (nodeKindCode (summaryKind summary)))
        , ("label", text (labelText (summaryLabel summary)))
        , ("amount_minor", maybeText (moneyMinor <$> summaryAmount summary))
        , ("currency", maybeText (currencyText <$> summaryAmount summary))
        , ("date", maybeDay (summaryDate summary))
        , ("status", nodeStatusValue (summaryStatus summary))
        , ("recorded_tx", maybeText (idText . txRefId <$> summaryRecordedIn summary))
        , ("gaps", ValueList (map gapValue (summaryGaps summary)))
        ]


nodeStatusValue :: NodeStatus -> ExportValue
nodeStatusValue = \case
    NodeActive -> status "active" []
    NodeDraft -> status "draft" []
    NodePosted -> status "posted" []
    NodeCancelled reason -> status "cancelled" [("reason", text (reasonToText reason))]
    NodeSuperseded by reason ->
        status
            "superseded"
            [ ("superseded_by", text (nodeRefId by))
            , ("reason", maybeText (reasonToText <$> reason))
            ]
    NodeWithdrawn reason -> status "withdrawn" [("reason", text (reasonToText reason))]
    NodeRetracted reason -> status "retracted" [("reason", text (reasonToText reason))]
    NodeReopened reason -> status "reopened" [("reason", text (reasonToText reason))]
    NodeInactive reason -> status "inactive" [("reason", text (reasonToText reason))]
    NodeMissing -> status "missing" []
    where
        status code' fields = ValueObject (("code", text code') : fields)


gapValue :: Gap -> ExportValue
gapValue = \case
    NoDecision -> gap "no-decision" []
    RecurrenceWithoutDecision occurrence ->
        gap
            "recurrence-without-decision"
            [ ("recurring", text (idText (occurrenceRecurring occurrence)))
            , ("day", text (T.show (occurrenceDay occurrence)))
            ]
    ScheduleWithoutDecision contract ->
        gap "schedule-without-decision" [("contract", text (idText contract))]
    NoFact -> gap "no-fact" []
    NoPolicy -> gap "no-policy" []
    NoCalculation -> gap "no-calculation" []
    EvidenceMissing -> gap "evidence-missing" []
    EvidenceWaived kind reason ->
        gap
            "evidence-waived"
            [ ("waiver_kind", text (T.pack (show kind)))
            , ("reason", text (reasonToText reason))
            ]
    EvidenceFileMissing -> gap "evidence-file-missing" []
    EvidenceFileAltered -> gap "evidence-file-altered" []
    EvidenceNotChecked -> gap "evidence-not-checked" []
    DanglingReferenceGap ref -> gap "dangling-reference" [("reference", text (nodeRefId ref))]
    TxUnknown -> gap "tx-unknown" []
    UnexplainedAmount amount ->
        gap
            "unexplained-amount"
            [ ("amount_minor", text (moneyMinor amount))
            , ("currency", text (currencyText amount))
            ]
    where
        gap code' fields = ValueObject (("code", text code') : fields)


edgeValue :: Edge -> ExportValue
edgeValue edge =
    ValueObject
        [ ("relation", text (relationCode (edgeRelation edge)))
        , ("from", text (nodeRefId (edgeFrom edge)))
        , ("to", text (nodeRefId (edgeTo edge)))
        , ("amount_minor", maybeText (moneyMinor <$> edgeAmount edge))
        , ("currency", maybeText (currencyText <$> edgeAmount edge))
        , ("effective_on", maybeDay (edgeEffectiveOn edge))
        , ("reason", maybeText (reasonToText <$> edgeReason edge))
        , ("recorded_tx", maybeText (idText . txRefId <$> edgeRecordedIn edge))
        , ("ended_tx", maybeText (idText . txRefId <$> edgeEndedIn edge))
        , ("ended_reason", maybeText (reasonToText <$> edgeEndedReason edge))
        , ("active", ValueBool (edgeActive edge))
        ]


-- 帳簿全体（FR-EXP-001） -----------------------------------------------------

allExport :: ExportScope -> BookState -> TraceProjection -> Either ExportError ExportDocument
allExport scope state projection = do
    journal <- journalRows scope state
    let
        reports =
            map
                (reportValue scope state)
                (filter (reportInRange scope) (allReports (bookReports state)))
        (nodes, edges) = traceValues scope Nothing projection
        (aggregates, withheld) = aggregateExport state
        omissions = OmissionEvidenceOriginals : withheld
    pure
        ExportDocument {
            documentKind = "all"
            , documentFormat = ExportJson
            , documentTable = Nothing
            , documentJson =
                Just
                    ( envelope
                        "all"
                        scope
                        omissions
                        ( [ ("book", bookValue state)
                          , ("journal", ValueList journal)
                          , ("accounts", ValueList (map accountValue accounts))
                          , ("counterparties", ValueList (map counterpartyValue counterparties))
                          , ("offices", ValueList (map officeValue offices))
                          , ("reports", ValueList reports)
                          , ("evidence", ValueList (map evidenceValue evidence))
                          ,
                              ( "trace"
                              , ValueObject
                                    [("nodes", ValueList nodes), ("edges", ValueList edges)]
                              )
                          ]
                            <> [("aggregates", ValueObject aggregates)]
                        )
                    )
            , documentText = Nothing
            , documentRows = Nothing
            , documentOmissions = omissions
            }
    where
        accounts = sortOn code (findAllAccounts (bookChart state))
        counterparties = findAllCounterparties (bookCounterparties state)
        offices = findAllOffices (bookOffices state)
        evidence = findAllEvidence (bookEvidence state)


-- | 帳簿の状態の欄の出し方（帳簿全体の出力、FR-EXP-001）。
data AggregateExport
    = -- | "aggregates" に、型の欄名と値のまま出す
      ExportAggregate
    | -- | 上の節で整えて出す（科目・仕訳・証憑など。証憑は所在を除く）
      CuratedSection
    | -- | 出さず、欠落として示す
      WithheldAggregate ExportOmission
    | -- | Tx を確定する途中だけの印（帳簿の記録ではない）
      TransientMark
    deriving stock (Eq, Show)


{- | 帳簿の状態の欄ごとの出し方。欄の名前は 'BookState' の欄名（'Query.ExportSpec' が欄の一覧と一致することを確かめる）。
表にない欄は出さず、'OmissionUnclassifiedAggregates' として示す：集約を足したときに、所在・鍵のような出してはならない
値が黙って出力に加わらないよう、出すことを決めたものだけを出す。
-}
aggregateClassification :: [(String, AggregateExport)]
aggregateClassification =
    [ ("identityState", CuratedSection)
    , ("accountState", CuratedSection)
    , ("periodState", ExportAggregate)
    , ("policyState", ExportAggregate)
    , ("factState", ExportAggregate)
    , ("ledgerState", CuratedSection)
    , ("evidenceState", CuratedSection)
    , ("assessmentState", ExportAggregate)
    , ("legalRuleState", ExportAggregate)
    , ("decisionState", ExportAggregate)
    , ("ingestionState", ExportAggregate)
    , ("clearingState", ExportAggregate)
    , ("reconciliationState", ExportAggregate)
    , ("assetState", ExportAggregate)
    , ("closingState", ExportAggregate)
    , ("reportState", CuratedSection)
    , ("officeState", CuratedSection)
    , ("counterpartyState", CuratedSection)
    , ("journalTemplateState", ExportAggregate)
    , ("contractState", ExportAggregate)
    , ("deadlineState", ExportAggregate)
    , ("taxpayerState", ExportAggregate)
    , ("preservationState", ExportAggregate)
    , -- 原本の保存先（封をした所在）と保管者の名前。原本と同じく出力に含めない
      ("storageState", WithheldAggregate OmissionStorageLocations)
    , ("taxState", ExportAggregate)
    , ("redactionState", ExportAggregate)
    , ("membershipState", ExportAggregate)
    , ("actorState", ExportAggregate)
    , ("managementState", ExportAggregate)
    , ("agentState", ExportAggregate)
    , ("taxReturnState", ExportAggregate)
    , ("productionProjectState", ExportAggregate)
    , ("royaltyState", ExportAggregate)
    , ("labelState", ExportAggregate)
    , ("lifecycleState", ExportAggregate)
    , ("epochAdvancedInTx", TransientMark)
    , ("actorAdvancePending", TransientMark)
    , ("headState", ExportAggregate)
    , ("transactions", ExportAggregate)
    ]


{- | "aggregates" に出す欄（欄の名前から末尾の @State@ を除く）と、出さなかった欄の欠落。
値は型の欄名・構成子名から取る（集約ごとに欄を手で並べない）が、どの欄を出すかは 'aggregateClassification' で決める。
-}
aggregateExport :: BookState -> ([(Text, ExportValue)], [ExportOmission])
aggregateExport state =
    ( [ (fromMaybe key (T.stripSuffix "State" key), value)
      | (name, (value, _)) <- exported
      , let
            key = T.pack name
      ]
    , nubOrd
        ( [ omission
          | (name, _) <- fields
          , Just (WithheldAggregate omission) <- [lookup name aggregateClassification]
          ]
            <> [OmissionUnclassifiedAggregates | any ((`notElem` map fst aggregateClassification) . fst) fields]
            -- 出した集約の中で伏せた欄
            <> Set.toList (foldMap (snd . snd) exported)
        )
    )
    where
        -- 値は使う欄だけ評価される（遅延）
        fields = zip (constrFields (toConstr state)) (gmapQ recordValue state)
        exported = [field | field@(name, _) <- fields, lookup name aggregateClassification == Just ExportAggregate]


{- | 集約の記録を 'Data' から構造化の値へ写し、伏せた欄の欠落も返す。集約ごとに欄を手で並べず、欄名と構成子名を型から取る。
金額（'Integer'）は桁あふれを避けて文字列、日付・時刻・UUID は ISO 形式の文字列にする。
どの記録の型のどの欄を出すかは 'recordClassification' で決め、表にない型・欄は出さずに未分類の欠落とする。
-}
recordValue :: Data a => a -> (ExportValue, Set ExportOmission)
recordValue x
    -- 封をした所在は、どの集約に現れても中身を出さない
    | Just (SealedLocator _) <- cast x = shown (ValueObject [("sealed", ValueBool True)])
    | Just t <- cast x = shown (ValueText t)
    | Just s <- cast x = shown (ValueText (T.pack (s :: String)))
    | Just n <- cast x = shown (ValueText (T.show (n :: Integer)))
    | Just n <- cast x = shown (ValueInteger (toInteger (n :: Int)))
    | Just b <- cast x = shown (ValueBool b)
    | Just d <- cast x = shown (ValueText (T.pack (iso8601Show (d :: Day))))
    | Just t <- cast x = shown (ValueText (T.pack (iso8601Show (t :: UTCTime))))
    | Just u <- cast x = shown (ValueText (UUID.toText (u :: UUID)))
    | Just c <- cast x = shown (ValueText (T.singleton (c :: Char)))
    -- 鍵・署名などのバイト列は 16 進の文字列
    | Just b <- cast x =
        shown
            ( ValueText
                (TE.decodeUtf8 (LBS.toStrict (Builder.toLazyByteString (Builder.byteStringHex (b :: ByteString)))))
            )
    -- 代数的でない型（浮動小数点など）は構成子の表示だけを示す（欄も構成子の一覧もない）
    | not (isAlgType (dataTypeOf x)) = shown (ValueText (T.pack (showConstr (toConstr x))))
    | otherwise = case (showConstr constr, values) of
        ("[]", _) -> shown (ValueList [])
        ("(:)", [h, ValueList rest]) -> (ValueList (h : rest), inner)
        ("Nothing", _) -> shown ValueNull
        ("Just", [v]) -> (v, inner)
        -- Map・Set は fromList の一つの欄（組の列）として現れる
        ("fromList", [v]) -> (v, inner)
        (name, _) | take 2 name == "(," -> (ValueList values, inner)
        (name, _) -> case Map.lookup (dataTypeName (dataTypeOf x)) recordClassification of
            Nothing -> (withheldValue, Set.singleton OmissionUnclassifiedFields)
            Just table
                | null labels -> case Map.lookup name table of
                    Just ExportField -> (positional name, inner)
                    other -> (withheldValue, withheldBy other)
                | otherwise ->
                    let
                        (shownFields, omitted) = foldr (decide table) ([], Set.empty) (zip labels children)
                    in
                        (ValueObject (tagged name shownFields), omitted)
    where
        shown v = (v, Set.empty)
        decide table (label, child) (kept, rest) = case Map.lookup label table of
            Just ExportField -> case collect child ([], rest) of
                (vs, omitted) -> (map (T.pack label,) vs <> kept, omitted)
            other -> (kept, withheldBy other <> rest)
        constr = toConstr x
        children = gmapQ recordValue x
        -- 値の列と欠落を一度に作る（別々に取り出すと、読み終えるまで子の組がすべて残る）
        (values, inner) = foldr collect ([], Set.empty) children
        collect (v, omitted) (vs, rest) =
            let
                !both = if Set.null omitted then rest else omitted <> rest
            in
                v `seq` (v : vs, both)
        labels = constrFields constr
        single = length (dataTypeConstrs (dataTypeOf x)) == 1
        tagged name pairs
            | single = pairs
            | otherwise = ("kind", ValueText (T.pack name)) : pairs
        positional name = case values of
            [] -> ValueText (T.pack name)
            [v] | single -> v
            _ -> ValueObject (tagged name [("values", ValueList values)])
        withheldValue = ValueObject [("withheld", ValueBool True)]
        withheldBy = \case
            Just WithheldAuthentication -> Set.singleton OmissionAuthenticationMaterial
            _ -> Set.singleton OmissionUnclassifiedFields


bookValue :: BookState -> ExportValue
bookValue state = case bookIdentity state of
    Nothing -> ValueNull
    Just book ->
        let
            contents = bookContents book
            Entity entityName entityKind = accountingEntity contents
        in
            ValueObject
                [ ("id", text (idText (bookId book)))
                , ("name", text (bookName contents))
                , ("entity_name", text entityName)
                , ("entity_kind", text (T.pack (show entityKind)))
                , ("currency", text (T.show (functionalCurrency contents)))
                , ("time_zone", text (displayTimeZone contents))
                ]


accountValue :: Account -> ExportValue
accountValue account =
    ValueObject
        [ ("id", text (idText (accountId account)))
        , ("code", text (code account))
        , ("name", text (name account))
        , ("type", text (T.toLower (T.pack (show (accountType account)))))
        , ("parent_id", maybeText (idText <$> parent account))
        , ("postable", ValueBool (postable account))
        , ("contra", ValueBool (contra account))
        , ("open_item", ValueBool (openItem account))
        , ("reconcilable", ValueBool (reconcilable account))
        , ("status", text (accountStatusCode (status account)))
        , ("subaccount_requirement", text (T.toLower (T.pack (show (subaccountRequirement account)))))
        ,
            ( "subaccounts"
            , ValueList
                [ ValueObject
                    [ ("id", text (idText (subaccountId sub)))
                    , ("code", text (subaccountCode sub))
                    , ("name", text (subaccountName sub))
                    , ("status", text (accountStatusCode (subaccountStatus sub)))
                    ]
                | sub <- Map.elems (subaccountsOf account)
                ]
            )
        ]
    where
        accountStatusCode = \case
            Account.Active -> "active"
            Account.Inactive _ -> "inactive"


counterpartyValue :: Counterparty.Counterparty -> ExportValue
counterpartyValue counterparty =
    ValueObject
        [ ("id", text (idText (counterpartyId counterparty)))
        , ("name", text (counterpartyName contents))
        , ("kana", maybeText (counterpartyKana contents))
        ,
            ( "registration_number"
            , maybeText (registrationNumberText <$> counterpartyRegistration contents)
            )
        ,
            ( "roles"
            , ValueList
                (map (text . T.toLower . T.pack . show) (toList (counterpartyRoles contents)))
            )
        , ("status", text statusCode)
        ]
    where
        contents = counterpartyContent counterparty
        statusCode = case counterpartyStatus counterparty of
            Counterparty.Active -> "active"
            Counterparty.Inactive _ -> "inactive"


officeValue :: Office.Office -> ExportValue
officeValue office =
    ValueObject
        [ ("id", text (idText (officeId office)))
        , ("name", text (officeName (officeContent office)))
        , ("opened_on", text (dayText (openedOn (officeContent office))))
        , ("closed_on", maybeDay (closedOn office))
        , ("primary", ValueBool (isPrimary office))
        ]


-- | 証憑のメタデータだけ。原本・所在・取得元は出さない。
evidenceValue :: Evidence -> ExportValue
evidenceValue evidence =
    ValueObject
        [ ("id", text (idText (evidenceId evidence)))
        , ("kind", text (documentKindCode (evidenceKind evidence)))
        , ("status", text statusCode)
        , ("counterparty_id", maybeText (idText <$> evidenceCounterparty evidence))
        , ("artifact_id", text (idText (artifactId artifact)))
        , ("original_name", text (artifactOriginalName artifact))
        , ("media_type", text (artifactMediaType artifact))
        , ("size_bytes", integer (artifactSize artifact))
        ,
            ( "hash"
            , ValueObject
                [ ("algorithm", text (digestAlgorithm (contentHash evidence)))
                , ("hex", text (digestHex (contentHash evidence)))
                ]
            )
        , ("transaction_date", readingValue dayText (readField dfTransactionDate evidence))
        ,
            ( "amount_minor"
            , readingValue moneyMinor (readField dfAmount evidence)
            )
        ,
            ( "counterparty_name"
            , readingValue id (readField dfCounterpartyName evidence)
            )
        ]
    where
        artifact = originalArtifact evidence
        statusCode = case evidenceStatus evidence of
            Evidence.Current -> "current"
            Evidence.Superseded _ _ -> "superseded"
            Evidence.Withdrawn _ -> "withdrawn"
        readingValue render = \case
            ConfirmedValue value ->
                ValueObject
                    [("value", text (render value)), ("confirmation", text "confirmed")]
            UnconfirmedValue value ->
                ValueObject
                    [("value", text (render value)), ("confirmation", text "unconfirmed")]
            NotRecorded -> ValueNull


-- 完全な税務調査向けの出力（FR-INS-005） -----------------------------
--
-- 最小版（`owl compliance export` の電子取引データ一覧と原本）を置き換えず、
-- 同じ出力先に区画を足す（設計書 6.20.8）。ここでは会計記録・税務上の判断・
-- 法定保存の評価・訂正の履歴・監査の証跡を一つの文書にまとめ、原本そのものは
-- 含めない（欠落として明示し、原本は compliance export の一式で渡す）。
-- 判定は規則の版・出典・確認状態を添え、専門家の保証や税務当局の認定のように
-- 表現しない（FR-RUL-006）。要確認の項目は隠さず `needs_review` に並べる。

inspectionExport
    :: ExportFormat -> ExportScope -> BookState -> TraceProjection -> Either ExportError ExportDocument
inspectionExport format scope state projection = do
    refusePartialScope scope
    journal <- journalRows scope state
    case format of
        ExportJson -> pure (document journal)
        ExportText -> pure (document journal) {documentJson = Nothing, documentText = Just (summary journal)}
        other -> Left (UnsupportedExportFormat other)
    where
        (aggregates, withheld) = aggregateExport state
        omissions =
            nubOrd
                ( OmissionEvidenceOriginals
                    : OmissionStorageLocations
                    : withheld
                )
        decisions = sortOn decisionId (allDecisions (bookDecisions state))
        (nodes, edges) = traceValues scope Nothing projection
        reviews = needsReviewItems scope state
        sections journal =
            [ ("book", bookValue state)
            , ("journal", ValueList journal)
            , ("accounts", ValueList (map accountValue accounts))
            , ("counterparties", ValueList (map counterpartyValue counterparties))
            , ("offices", ValueList (map officeValue offices))
            , ("reports", ValueList reports)
            , ("evidence", ValueList (map evidenceValue evidence))
            , ("decisions", ValueList (map (decisionDetailValue state) decisions))
            , ("tax", taxValue state)
            , ("preservation", preservationValue state)
            , ("taxpayer", taxpayerValue state)
            , ("legal_rules", ValueList (map legalRuleValue adoptedRules))
            , ("corrections", correctionsValue scope state)
            ,
                ( "audit_trail"
                , ValueObject [("nodes", ValueList nodes), ("edges", ValueList edges)]
                )
            , ("needs_review", ValueList reviews)
            , ("storage", ValueList (map (storageLocationValue state) locations))
            , ("aggregates", ValueObject aggregates)
            , ("notices", ValueList (map text inspectionNotices))
            ]
        document journal =
            ExportDocument {
                documentKind = "inspection"
                , documentFormat = format
                , documentTable = Nothing
                , documentJson = Just (envelope "inspection" scope omissions (sections journal))
                , documentText = Nothing
                , documentRows = Nothing
                , documentOmissions = omissions
                }
        summary journal =
            T.unlines $
                [ "税務調査向け出力（完全版）"
                , "対象期間：" <> maybe "指定なし" dayText (scopeFrom scope) <> " 〜 " <> maybe "指定なし" dayText (scopeTo scope)
                , "仕訳明細：" <> T.show (length journal) <> "件"
                , "会計判断：" <> T.show (length decisions) <> "件"
                , "証憑：" <> T.show (length evidence) <> "件（原本は含みません）"
                , "税務判定：" <> T.show (length (allTaxAssessments (bookTax state))) <> "件"
                , "法定保存の評価："
                    <> T.show (length (allComplianceAssessments (bookPreservation state)))
                    <> "件"
                , "固定資産：" <> T.show (length (allResources (bookAssets state))) <> "件"
                , "消込：" <> T.show (length (findAllClearings (bookClearing state))) <> "件"
                , "照合：" <> T.show (length (allReconciliations (bookReconciliation state))) <> "件"
                , "契約：" <> T.show (length (findAllContracts (bookContracts state))) <> "件"
                , "原本の保存先：" <> T.show (length locations) <> "件（封をした所在と保管者は含みません）"
                , "構成員：" <> T.show (length (findAllMembers (bookMembership state))) <> "件"
                , "訂正・取消の履歴：" <> T.show (length (correctionEntries scope state)) <> "件"
                , "監査の証跡：記録 " <> T.show (length nodes) <> "件、関係 " <> T.show (length edges) <> "件"
                , "要確認："
                ]
                    <> map (("  - " <>) . reviewLine) reviews
                    <> [ "注記：専門家の保証でも税務当局の認定でもありません。"
                       , "注記：証憑の原本は税務調査向け一式（compliance export）のフォルダにあります。"
                       ]
        reviewLine value = case value of
            ValueObject pairs ->
                T.intercalate
                    " "
                    [ fromMaybe "" (textOf "kind_label" pairs)
                    , fromMaybe "" (textOf "id" pairs)
                    , fromMaybe "" (textOf "reason_label" pairs)
                    ]
            _ -> ""
        textOf key pairs = case lookup key pairs of
            Just (ValueText value) -> Just value
            _ -> Nothing
        accounts = sortOn code (findAllAccounts (bookChart state))
        counterparties = findAllCounterparties (bookCounterparties state)
        offices = findAllOffices (bookOffices state)
        evidence = findAllEvidence (bookEvidence state)
        reports =
            map
                (reportValue scope state)
                (filter (reportInRange scope) (allReports (bookReports state)))
        locations =
            nubOrdOn
                locationId
                (concatMap (\item -> findLocationsOf (evidenceId item) (bookStorage state)) evidence)
        adoptedRules =
            sortOn
                (\rule -> (ruleIdText (ruleId rule), ruleVersionNumber (ruleVersion rule)))
                (concatMap ruleSetRules (adoptedRuleSets (bookLegalRules state)))


{- | 原本を最後に観測した保存先の区画。封をした所在と保管者の名前は出さず、
観測した状態・時刻と検証の記録だけを示す（過去の確認を現在の状態として扱わない、ST4）。
-}
storageLocationValue :: BookState -> StorageLocation -> ExportValue
storageLocationValue state location =
    ValueObject
        [ ("location_id", text (idText (locationId location)))
        , ("evidence_id", text (idText (locationEvidence input)))
        , ("storage_id", text (idText (locationStorage input)))
        , ("provider_type", maybeText (providerTypeCode . providerType . storageInput <$> provider))
        , ("availability", maybeText (availabilityCode . observedAvailability <$> observation))
        , ("observed_at", maybeText (timeText . observedAt <$> observation))
        , ("last_verified_at", maybeText (timeText <$> lastVerifiedAt location))
        , ("verifications", ValueList (map verificationValue (locationVerifications location)))
        ]
    where
        input = locationInput location
        provider = findStorage (locationStorage input) (bookStorage state)
        observation = currentObservation location
        verificationValue verification =
            ValueObject
                [ ("verification_id", text (idText (verificationId verification)))
                , ("kind", text (verificationKindCode (verificationKind verification)))
                , ("verified_at", text (timeText (verifiedAt verification)))
                , ("result", text (verificationResultCode (verificationResult verification)))
                ]


providerTypeCode :: ProviderType -> Text
providerTypeCode = \case
    LocalFilesystem -> "local-filesystem"
    ExternalDisk -> "external-disk"
    NetworkFilesystem -> "network-filesystem"
    ObjectStorage -> "object-storage"
    PeerHosted -> "peer-hosted"


availabilityCode :: Availability -> Text
availabilityCode = \case
    Claimed -> "claimed"
    Verified -> "verified"
    Online -> "online"
    Offline -> "offline"
    Unreachable -> "unreachable"
    Missing -> "missing"
    Corrupted -> "corrupted"
    Unknown -> "unknown"


verificationKindCode :: VerificationKind -> Text
verificationKindCode = \case
    MetadataRegistered -> "metadata-registered"
    ContentHashVerified -> "content-hash-verified"
    StorageObjectExists -> "storage-object-exists"
    StorageObjectReadable -> "storage-object-readable"
    OriginalFormatReadable -> "original-format-readable"
    RetentionPolicyChecked -> "retention-policy-checked"
    BackupChecked -> "backup-checked"
    Searchable -> "searchable"
    RetrievalTested -> "retrieval-tested"


verificationResultCode :: VerificationResult -> Text
verificationResultCode = \case
    Passed -> "passed"
    Failed _ -> "failed"
    NotPerformed _ -> "not-performed"


-- | キーで重複を取り除く（最初のものを残す）。
nubOrdOn :: Ord b => (a -> b) -> [a] -> [a]
nubOrdOn key = go Set.empty
    where
        go _ [] = []
        go seen (x : xs)
            | Set.member (key x) seen = go seen xs
            | otherwise = x : go (Set.insert (key x) seen) xs


inspectionNotices :: [Text]
inspectionNotices =
    [ "not-an-expert-guarantee"
    , "not-a-tax-authority-certification"
    , "originals-are-in-the-compliance-export-folder"
    ]


{- | 完全な出力・hledger・専門家向け資料では、科目・取引先の部分フィルタを受けない。
部分だけを出すと貸借や全体像が崩れるため、黙って無視せず拒否する。
-}
refusePartialScope :: ExportScope -> Either ExportError ()
refusePartialScope scope
    | isJust (scopeAccount scope) || isJust (scopeCounterparty scope) =
        Left UnsupportedExportScope
    | otherwise = Right ()


decisionDetailValue :: BookState -> AccountingDecision -> ExportValue
decisionDetailValue state decision =
    ValueObject
        [ ("id", text (idText (decisionId decision)))
        , ("kind", text (decisionKindCode (inputKind input)))
        , ("treatment", text (treatmentCode (inputTreatment input)))
        , ("policy", maybeText (displayPolicyRef <$> decisionPolicy decision))
        , ("reason", statedReasonValue decision)
        , ("decided_on", text (dayText (inputDecidedOn input)))
        , ("effective_on", text (dayText (inputEffectiveOn input)))
        , ("status", decisionStatusValue (decisionStatus decision))
        , ("actor", text (subjectNameIn (bookActors state) (inputActor input)))
        , ("manual", ValueBool (inputManual input))
        , ("subjects", ValueList (map (text . nodeRefId . EntityNode) (toList (inputSubjects input))))
        ,
            ( "based_on"
            , ValueList
                [ ValueObject
                    [("fact_id", text (idText fact)), ("revision", integer revision)]
                | (fact, revision) <- Map.toList (decisionBasedOn decision)
                ]
            )
        ,
            ( "basis_facts"
            , ValueList
                [ ValueObject [("name", text key), ("value", text value)]
                | (key, value) <- inputBasisFacts input
                ]
            )
        , ("calculation", maybe ValueNull calculationValue (inputCalculation input))
        ]
    where
        input = decisionInput decision


decisionStatusValue :: DecisionStatus -> ExportValue
decisionStatusValue = \case
    Decision.Proposed -> statusObject "proposed" []
    Decision.Confirmed -> statusObject "confirmed" []
    Decision.Superseded by reason ->
        statusObject
            "superseded"
            [("superseded_by", text (idText by)), ("reason", text (reasonToText reason))]
    Decision.Withdrawn reason ->
        statusObject "withdrawn" [("reason", text (reasonToText reason))]


statusObject :: Text -> [(Text, ExportValue)] -> ExportValue
statusObject code' fields = ValueObject (("code", text code') : fields)


calculationValue :: Calculation -> ExportValue
calculationValue calculation =
    ValueObject
        [ ("method", text (calculationMethod calculation))
        ,
            ( "inputs"
            , ValueList
                [ ValueObject [("name", text key), ("value", text (rationalText value))]
                | (key, value) <- calculationInputs calculation
                ]
            )
        , ("steps", ValueList (map text (calculationSteps calculation)))
        , ("result_minor", text (moneyMinor (calculationResult calculation)))
        , ("currency", text (currencyText (calculationResult calculation)))
        , ("rounding", maybe ValueNull roundingValue (calculationRounding calculation))
        ]


roundingValue :: RoundingResult -> ExportValue
roundingValue rounding =
    ValueObject
        [ ("exact", text (rationalText (exact rounding)))
        , ("rounded_minor", text (T.show (rounded rounding)))
        , ("method", text (T.pack (show (method rounding))))
        ]


rationalText :: Rational -> Text
rationalText value =
    T.show (numerator value) <> "/" <> T.show (denominator value)


legalRuleRefValue :: LegalRuleRef -> ExportValue
legalRuleRefValue (LegalRuleRef rule version reviewStatus) =
    ValueObject
        [ ("rule_id", text (ruleIdText rule))
        , ("version", integer (fromIntegral (ruleVersionNumber version)))
        , ("review_status", text (reviewStatusCode reviewStatus))
        ]


reviewStatusCode :: ReviewStatus -> Text
reviewStatusCode = \case
    LegalRule.Draft -> "draft-needs-review"
    PrimarySourceChecked -> "primary-source-checked"


legalRuleValue :: LegalRule -> ExportValue
legalRuleValue rule =
    ValueObject
        [ ("rule_id", text (ruleIdText (ruleId rule)))
        , ("version", integer (fromIntegral (ruleVersionNumber (ruleVersion rule))))
        , ("review_status", text (reviewStatusCode (review rule)))
        , ("effective_from", text (dayText (appliesFrom (effective rule))))
        , ("effective_until", maybeDay (appliesUntil (effective rule)))
        ,
            ( "source"
            , ValueObject
                [ ("authority", text (authority (source rule)))
                , ("title", text (title (source rule)))
                , ("url", text (url (source rule)))
                , ("published_on", text (dayText (publishedOn (source rule))))
                , ("provision", text (provision (source rule)))
                , ("verified_on", maybeDay (verifiedOn (source rule)))
                ]
            )
        ]


taxValue :: BookState -> ExportValue
taxValue state =
    ValueObject
        [ ("assessments", ValueList (map taxAssessmentValue assessments))
        , ("registration_checks", ValueList (map registrationCheckValue checks))
        ]
    where
        assessments = sortOn taxAssessmentId (allTaxAssessments (bookTax state))
        checks = allRegistrationChecks (bookTax state)


taxAssessmentValue :: TaxAssessment -> ExportValue
taxAssessmentValue assessment =
    ValueObject
        [ ("id", text (idText (taxAssessmentId assessment)))
        , ("subject", text (nodeRefId (EntityNode (taxSubject input))))
        , ("tax_period", text (taxPeriodText (taxPeriod input)))
        , ("category", text (taxCategoryCode (taxCategory input)))
        , ("rate", maybeText (rationalText <$> taxRate input))
        , ("taxable_amount_minor", maybeText (moneyMinor <$> taxableAmount input))
        , ("tax_amount_minor", maybeText (moneyMinor <$> taxAmount input))
        , ("currency", text "JPY")
        , ("evidence_ids", ValueList (map (text . idText) (taxEvidence input)))
        , ("counterparty_id", maybeText (idText <$> taxCounterparty input))
        , ("transaction_day", maybeDay (taxTransactionDay input))
        , ("basis", taxBasisValue (taxAssessmentBasis assessment))
        , ("open_conditions", ValueList [text c | Condition c <- taxAssessmentOpenConditions assessment])
        , ("deduction", deductionValue (taxAssessmentDeduction assessment))
        ,
            ( "deduction_rules"
            , ValueList (map legalRuleRefValue (taxAssessmentDeductionRules assessment))
            )
        ,
            ( "registration_standing"
            , maybeText (registrationStandingCode <$> taxAssessmentRegistration assessment)
            )
        , ("rule_set_version", text (ruleSetVersionText (taxAssessmentRules assessment)))
        , ("evaluated_at", text (T.show (taxAssessmentEvaluatedAt assessment)))
        , ("status", taxStatusValue (taxAssessmentStatus assessment))
        , ("needs_review", ValueBool (needsReview assessment))
        , ("rounding", maybe ValueNull roundingValue (taxAssessmentCalculation assessment))
        ]
    where
        input = taxAssessmentInput assessment


taxCategoryCode :: TaxCategory -> Text
taxCategoryCode = \case
    Taxable -> "taxable"
    NonTaxable -> "non-taxable"
    NotSubjectToTax -> "not-subject-to-tax"
    ExportExempt -> "export-exempt"


taxBasisValue :: TaxBasis -> ExportValue
taxBasisValue = \case
    RuleBasis ref -> statusObject "rule" [("rule", legalRuleRefValue ref)]
    NoRuleBasis gap -> statusObject "no-rule-needs-review" [("gap", text (T.pack (show gap)))]


deductionValue :: DeductionEligibility -> ExportValue
deductionValue = \case
    DeductionNotEvaluated -> statusObject "not-evaluated" []
    DeductionEligible amount ->
        statusObject "eligible" [("amount_minor", text (moneyMinor amount))]
    DeductionPartial ratio amount ->
        statusObject
            "partial-transitional"
            [ ("ratio", text (rationalText ratio))
            , ("amount_minor", text (moneyMinor amount))
            ]
    DeductionNotEligible -> statusObject "not-eligible" []
    DeductionNeedsReview reasons ->
        statusObject "needs-review" [("reasons", ValueList (map text reasons))]
    DeductionNotApplicable -> statusObject "not-applicable" []


registrationStandingCode :: RegistrationStanding -> Text
registrationStandingCode = \case
    StandingUnknown -> "unknown"
    StandingRegistered -> "registered"
    StandingNotRegistered -> "not-registered"


taxStatusValue :: TaxAssessmentStatus -> ExportValue
taxStatusValue = \case
    CurrentAssessment -> statusObject "current" []
    Superseded by reason ->
        statusObject
            "superseded"
            [("superseded_by", text (idText by)), ("reason", text (reasonToText reason))]


registrationCheckValue :: RegistrationCheck -> ExportValue
registrationCheckValue check =
    ValueObject
        [ ("id", text (idText (checkId check)))
        , ("counterparty_id", text (idText (checkCounterparty check)))
        , ("registration_number", text (checkNumber check))
        , ("format_valid", ValueBool (checkFormatValid check))
        , ("status", registrationStatusValue (checkStatus check))
        , ("checked_at", text (T.show (checkCheckedAt check)))
        , ("source", text (checkSource check))
        ]


registrationStatusValue :: RegistrationStatus -> ExportValue
registrationStatusValue = \case
    RegistrationUnknown -> statusObject "unknown" []
    RegistrationActive from untilDay ->
        statusObject
            "active"
            [("from", text (dayText from)), ("until", maybeDay untilDay)]
    RegistrationInactive -> statusObject "inactive" []


preservationValue :: BookState -> ExportValue
preservationValue state =
    ValueObject
        [ ("classifications", ValueList (map classificationValue classifications))
        , ("obligations", ValueList (map obligationValue obligations))
        , ("records", ValueList (map (preservationRecordValue state) records))
        , ("declarations", ValueList (map declarationValue declarations))
        , ("assessments", ValueList (map complianceValue assessments))
        ]
    where
        preservation = bookPreservation state
        classifications = allClassifications preservation
        obligations = allObligations preservation
        records = allPreservationRecords preservation
        declarations = allDeclarations preservation
        assessments = allComplianceAssessments preservation


classificationValue :: (Id 'KEvidence, [Classification]) -> ExportValue
classificationValue (evidence, history) =
    ValueObject
        [ ("evidence_id", text (idText evidence))
        ,
            ( "history"
            , ValueList
                [ ValueObject
                    [ ("profile", text (T.pack (show (classifiedProfile item))))
                    , ("basis", text (T.pack (show (classificationBasis item))))
                    ]
                | item <- history
                ]
            )
        ]


obligationValue :: PreservationObligation -> ExportValue
obligationValue obligation =
    ValueObject
        [ ("id", text (idText (obligationId obligation)))
        , ("evidence_id", text (idText (obligationEvidence obligation)))
        , ("tax_period", text (taxPeriodText (obligationPeriod obligation)))
        , ("category", text (T.pack (show (obligationCategory (obligationInput obligation)))))
        , ("base_day", maybeDay (obligationBaseDay (obligationInput obligation)))
        ,
            ( "status"
            , case obligationStatus obligation of
                ActiveObligation -> statusObject "active" []
                Released reason refs ->
                    statusObject
                        "released"
                        [ ("reason", text (reasonToText reason))
                        , ("rules", ValueList (map legalRuleRefValue refs))
                        ]
            )
        ,
            ( "retention_history"
            , ValueList (map retentionRecordValue (toList (obligationRetention obligation)))
            )
        ]


retentionRecordValue :: RetentionRecord -> ExportValue
retentionRecordValue record =
    ValueObject
        [ ("rule_set_version", text (ruleSetVersionText (recordedRuleSet record)))
        , ("reason", maybeText (reasonToText <$> recordedReason record))
        ,
            ( "components"
            , ValueList
                [ ValueObject
                    [ ("from", text (dayText (componentStart component)))
                    , ("until", text (dayText (componentUntil component)))
                    , ("basis", legalRuleRefValue (componentBasis component))
                    ]
                | component <- retentionComponents (recordedResult record)
                ]
            )
        ,
            ( "gaps"
            , ValueList (map (text . T.pack . show) (retentionGaps (recordedResult record)))
            )
        ]


preservationRecordValue :: BookState -> PreservationRecord -> ExportValue
preservationRecordValue state record =
    ValueObject
        [ ("id", text (idText (recordId record)))
        , ("evidence_id", text (idText (recordEvidence record)))
        , ("obligation_id", maybeText (idText <$> recordObligation record))
        , ("measure", text (T.pack (show (recordMeasure record))))
        , ("performed_at", text (T.show (recordPerformedAt record)))
        , ("performed_by", text (subjectNameIn (bookActors state) (recordPerformedBy record)))
        , ("detail", text (recordDetail record))
        , ("location_id", maybeText (idText <$> recordLocation record))
        ]


declarationValue :: (TaxPeriodId, [PracticeDeclaration]) -> ExportValue
declarationValue (period, history) =
    ValueObject
        [ ("tax_period", text (taxPeriodText period))
        ,
            ( "history"
            , ValueList
                [ ValueObject
                    [ ("arrangement", text (T.pack (show (declaredArrangement item))))
                    ,
                        ( "answers"
                        , ValueList
                            [ ValueObject
                                [ ("condition", text condition)
                                , ("answer", ValueBool answer)
                                ]
                            | (Condition condition, answer) <- Map.toList (declaredAnswers item)
                            ]
                        )
                    ]
                | item <- history
                ]
            )
        ]


complianceValue :: ComplianceAssessment -> ExportValue
complianceValue assessment =
    ValueObject
        [ ("id", text (idText (complianceId assessment)))
        , ("evidence_id", text (idText (complianceEvidence assessment)))
        , ("result", text (complianceResultCode (complianceResult assessment)))
        , ("rules", ValueList (map legalRuleRefValue (complianceRules assessment)))
        ,
            ( "rule_set_version"
            , maybeText (ruleSetVersionText <$> complianceRuleSet assessment)
            )
        , ("findings", ValueList (map (text . T.pack . show) (complianceFindings assessment)))
        , ("evaluated_at", text (T.show (complianceEvaluatedAt assessment)))
        , ("supersedes", maybeText (idText <$> complianceSupersedes assessment))
        ]


complianceResultCode :: ComplianceResult -> Text
complianceResultCode = \case
    Compliant -> "compliant"
    PartiallyCompliant -> "partially-compliant"
    NonCompliant -> "non-compliant"
    NotApplicable -> "not-applicable"
    NeedsReview -> "needs-review"
    NotEvaluated -> "not-evaluated"


taxpayerValue :: BookState -> ExportValue
taxpayerValue state = case findTaxpayer (bookTaxpayer state) of
    Nothing -> ValueNull
    Just taxpayer ->
        ValueObject
            [ ("id", text (idText (taxpayerId taxpayer)))
            , ("legal_name", text (legalName (taxpayerContent taxpayer)))
            , ("business_name", maybeText (businessName (taxpayerContent taxpayer)))
            ,
                ( "profiles"
                , ValueList
                    [ profileHistoryValue taxpayer profile
                    | profile <- sortOn profilePeriod (currentProfiles taxpayer)
                    ]
                )
            ]


profileHistoryValue :: Taxpayer -> PeriodProfile -> ExportValue
profileHistoryValue taxpayer profile =
    ValueObject
        [ ("tax_period", text (taxPeriodText (profilePeriod profile)))
        ,
            ( "history"
            , ValueList
                [ ValueObject
                    [ ("profile", profileValue (recordedProfile record))
                    , ("correction_reason", maybeText (reasonToText <$> recordedCorrection record))
                    ]
                | record <- profileHistory (profilePeriod profile) taxpayer
                ]
            )
        ,
            ( "methods"
            , ValueList
                [ ValueObject
                    [ ("method", text (T.pack (show (selectedMethod (methodSelection method)))))
                    , ("eligibility", text (T.pack (show (methodEligibility method))))
                    , ("rule_set_version", text (ruleSetVersionText (methodRules method)))
                    ]
                | method <- methodHistory (profilePeriod profile) taxpayer
                ]
            )
        ]


profileValue :: PeriodProfile -> ExportValue
profileValue profile =
    ValueObject
        [ ("from", text (dayText (rangeStart (profileRange profile))))
        , ("to", text (dayText (rangeEnd (profileRange profile))))
        , ("taxpayer_type", text (T.pack (show (profileTaxpayerType profile))))
        , ("filing", text (T.pack (show (profileFiling profile))))
        , ("consumption_tax", text (T.pack (show (profileConsumptionTax profile))))
        ,
            ( "invoice_registration"
            , case profileInvoice profile of
                Registered number day ->
                    statusObject
                        "registered"
                        [ ("number", text (registrationNumberText number))
                        , ("registered_on", text (dayText day))
                        ]
                NotRegistered -> statusObject "not-registered" []
            )
        , ("rule_set_version", text (ruleSetVersionText (profileRules profile)))
        , ("base_taxable_sales_minor", maybeText (moneyMinor <$> profileBaseTaxableSales profile))
        , ("base_sales_minor", maybeText (moneyMinor <$> profileBaseSales profile))
        ]


-- | 訂正・取消の履歴：反対仕訳・訂正・調整の由来と、取り消された仕訳、置き換えられた判断。
correctionEntries :: ExportScope -> BookState -> [JournalEntry]
correctionEntries scope state =
    sortOn
        (\entry -> (accountingDate entry, entryId entry))
        [ entry
        | entry <- findPostedEntries ledger <> findDraftEntries ledger
        , inRange scope (accountingDate entry)
        , isCorrection entry
        ]
    where
        ledger = bookLedger state
        isCorrection entry =
            isJust (reversedBy entry)
                || case origin entry of
                    ReversalOf _ _ -> True
                    CorrectionOf _ _ _ -> True
                    AdjustmentOf _ _ -> True
                    _ -> False


correctionsValue :: ExportScope -> BookState -> ExportValue
correctionsValue scope state =
    ValueObject
        [
            ( "entries"
            , ValueList
                [ ValueObject
                    [ ("journal_id", text (idText (entryId entry)))
                    , ("accounting_date", text (dayText (accountingDate entry)))
                    , ("origin_kind", text (originKindCode (origin entry)))
                    , ("related_entry_id", maybeText (idText <$> originRelated (origin entry)))
                    , ("reversed_by_id", maybeText (idText <$> reversedBy entry))
                    , ("reason", maybeText (reasonToText <$> originReason (origin entry)))
                    ]
                | entry <- correctionEntries scope state
                ]
            )
        ,
            ( "decisions"
            , ValueList
                [ decisionDetailValue state decision
                | decision <- allDecisions (bookDecisions state)
                , case decisionStatus decision of
                    Decision.Superseded _ _ -> True
                    Decision.Withdrawn _ -> True
                    _ -> False
                ]
            )
        ]
    where
        originReason = \case
            ReversalOf _ reason -> Just reason
            CorrectionOf _ reason _ -> Just reason
            AdjustmentOf _ _ -> Nothing
            Manual reason -> Just reason
            _ -> Nothing


-- | 要確認のまま残っている項目（隠さない）。専門家向け資料でも先頭に並べる。
needsReviewItems :: ExportScope -> BookState -> [ExportValue]
needsReviewItems scope state =
    taxReviews <> complianceReviews <> draftReviews <> evidenceReviews <> ruleReviews
    where
        item kind identifier reason =
            ValueObject
                [ ("kind", text kind)
                , ("kind_label", text (kindLabel kind))
                , ("id", text identifier)
                , ("reason", text reason)
                , ("reason_label", text (reasonLabel reason))
                ]
        kindLabel = \case
            "tax-assessment" -> "税務判定"
            "compliance-assessment" -> "法定保存の評価"
            "draft-journal" -> "下書き仕訳"
            "evidence" -> "証憑"
            "legal-rule" -> "法令の規則"
            other -> other
        reasonLabel = \case
            "needs-review" -> "要確認のまま残っている"
            "draft-not-posted" -> "下書きのため未確定（集計に含めていない）"
            "unconfirmed-fields" -> "記載事項が未確認"
            "draft-rule" -> "一次資料未確認の規則による判定"
            "transaction-day-missing" -> "取引日が未記録のため対象期間の集計に含めていない"
            other -> other
        taxReviews =
            [ item "tax-assessment" (idText (taxAssessmentId assessment)) reason
            | assessment <- allTaxAssessments (bookTax state)
            , let
                input = taxAssessmentInput assessment
                inPeriod = case taxTransactionDay input of
                    Just day -> inRange scope day
                    Nothing -> False
                bounded = isJust (scopeFrom scope) || isJust (scopeTo scope)
            , (needsReview assessment && (inPeriod || not bounded))
                || (bounded && isNothing (taxTransactionDay input))
            , let
                reason =
                    if bounded && isNothing (taxTransactionDay input)
                        then "transaction-day-missing"
                        else "needs-review"
            ]
        complianceReviews =
            [ item
                "compliance-assessment"
                (idText (complianceId assessment))
                (complianceResultCode (complianceResult assessment))
            | assessment <- allComplianceAssessments (bookPreservation state)
            , complianceResult assessment `elem` [NeedsReview, NotEvaluated, PartiallyCompliant, NonCompliant]
            ]
        draftReviews =
            [ item "draft-journal" (idText (entryId entry)) "draft-not-posted"
            | entry <- findDraftEntries (bookLedger state)
            , inRange scope (accountingDate entry)
            ]
        evidenceReviews =
            [ item "evidence" (idText (evidenceId evidence)) "unconfirmed-fields"
            | evidence <- findAllEvidence (bookEvidence state)
            , unconfirmed evidence
            ]
        unconfirmed evidence =
            isUnconfirmed (readField dfTransactionDate evidence)
                || isUnconfirmed (readField dfAmount evidence)
                || isUnconfirmed (readField dfCounterpartyName evidence)
        isUnconfirmed = \case
            UnconfirmedValue _ -> True
            _ -> False
        ruleReviews =
            [ item
                "legal-rule"
                (ruleIdText (ruleId rule) <> "@" <> T.show (ruleVersionNumber (ruleVersion rule)))
                "draft-rule"
            | set <- adoptedRuleSets (bookLegalRules state)
            , rule <- ruleSetRules set
            , review rule == LegalRule.Draft
            ]


-- hledger 形式の出力（FR-INT-001） ----------------------------------
--
-- journal 形式（hledger.org の journal manual / SPEC-journal、2026-12-19 確認）：
-- 日付行（YYYY-MM-DD、任意で状態記号 !・摘要・; コメント）、明細行は字下げして
-- 科目名（単一空白まで、階層は : 区切り）、2 つ以上の空白、符号付き金額。
-- 取引内の金額合計はゼロでなければならない。借方を正、貸方を負とし、
-- 金額は最小単位（JPY は円）の整数に通貨コードを付ける。
-- 摘要・科目名の ;・改行・連続空白・: は形式を壊すので置き換える。
-- 貸借の合わない下書きは hledger が読めないため出さず、件数をコメントに明示する。

hledgerExport :: ExportScope -> BookState -> Either ExportError ExportDocument
hledgerExport scope state = do
    refusePartialScope scope
    entries <- traverse (hledgerEntry state) included
    pure
        ExportDocument {
            documentKind = "hledger"
            , documentFormat = ExportHledgerFormat
            , documentTable = Nothing
            , documentJson = Nothing
            , documentText = Just (T.unlines (header <> concat entries))
            , documentRows = Just (length included)
            , documentOmissions =
                [ OmissionHledgerDetails
                , OmissionDecisionRationale
                , OmissionRelations
                , OmissionEvidenceOriginals
                ]
            }
    where
        candidates =
            sortOn
                (\entry -> (accountingDate entry, entryId entry))
                [ entry
                | entry <- findPostedEntries (bookLedger state) <> findDraftEntries (bookLedger state)
                , inRange scope (accountingDate entry)
                ]
        (included, excluded) = partition balanced candidates
        balanced entry =
            sum
                [ signedAmount line
                | line <- journalLines entry
                ]
                == 0
                && not (null (journalLines entry))
        signedAmount line = case lineSide line of
            Debit -> minor (toMoney (lineAmount line))
            Credit -> negate (minor (toMoney (lineAmount line)))
        header =
            [ "; owl export hledger: a copy of the OWL ledger, not the original (FR-INT-003)"
            , "; plaintext, not encrypted. Amounts are signed minor units (JPY = yen); debit is positive."
            , "; drafts are marked ! and unbalanced drafts are excluded: "
                <> T.show (length excluded)
                <> " excluded"
            , "; omissions: decision rationale, relations, evidence originals (see owl export inspection)"
            , "commodity 1000. JPY"
            , ""
            ]


hledgerEntry :: BookState -> JournalEntry -> Either ExportError [Text]
hledgerEntry state entry = do
    postings <- traverse (hledgerPosting state entry) (journalLines entry)
    pure $
        [ dayText (accountingDate entry)
            <> statusMark
            <> " "
            <> hledgerDescription (description entry)
            <> "  ; owl_entry:"
            <> idText (entryId entry)
            <> ", owl_kind:"
            <> entryKindCode (entryKind entry)
            <> ", owl_status:"
            <> entryStatusCode (entryStatus entry)
        ]
            <> postings
            <> [""]
    where
        statusMark = case entryStatus entry of
            Draft -> " !"
            Posted -> " *"


hledgerPosting :: BookState -> JournalEntry -> JournalLine -> Either ExportError Text
hledgerPosting state _entry line = do
    account <-
        maybe
            (Left (UnknownExportAccount (lineAccount line)))
            Right
            (findAccount (lineAccount line) (bookChart state))
    subaccount <- case lineSubaccount line of
        Nothing -> Right Nothing
        Just subId ->
            maybe
                (Left (UnknownExportSubaccount subId))
                (Right . Just)
                (findSubaccount (lineAccount line) subId (bookChart state))
    counterparty <- case lineCounterparty line of
        Nothing -> Right Nothing
        Just counterpartyId' ->
            maybe
                (Left (UnknownExportCounterparty counterpartyId'))
                (Right . Just)
                (findCounterparty counterpartyId' (bookCounterparties state))
    let
        path =
            T.intercalate
                ":"
                ( map hledgerAccountComponent (accountPath state account)
                    <> maybe [] (\sub -> [hledgerAccountComponent (subaccountName sub)]) subaccount
                )
        amount = toMoney (lineAmount line)
        signed = case lineSide line of
            Debit -> minor amount
            Credit -> negate (minor amount)
        comment =
            T.concat
                [ maybe
                    ""
                    (\cp -> "  ; counterparty:" <> hledgerTagValue (counterpartyName (counterpartyContent cp)))
                    counterparty
                , maybe "" (\memo -> "  ; memo:" <> hledgerTagValue memo) (lineMemo line)
                ]
    pure
        ( "    "
            <> path
            <> "  "
            <> T.show signed
            <> " "
            <> currencyText amount
            <> comment
        )


-- | 科目の階層（根からその科目まで）。循環していても止まるよう辿った科目を覚える。
accountPath :: BookState -> Account -> [Text]
accountPath state = go []
    where
        go seen account
            | accountId account `elem` seen = [name account]
            | otherwise = case parent account >>= \p -> findAccount p (bookChart state) of
                Nothing -> [name account]
                Just parentAccount -> go (accountId account : seen) parentAccount <> [name account]


-- | 科目名の 1 要素：区切り文字（:・;・改行・連続空白・括弧の先頭）を潰す。
hledgerAccountComponent :: Text -> Text
hledgerAccountComponent raw =
    let
        cleaned =
            T.unwords . T.words $
                T.map
                    ( \case
                        ':' -> '：'
                        ';' -> '；'
                        '[' -> '［'
                        ']' -> '］'
                        '(' -> '（'
                        ')' -> '）'
                        c -> c
                    )
                    raw
    in
        if T.null cleaned then "unnamed" else cleaned


hledgerDescription :: Text -> Text
hledgerDescription raw =
    let
        cleaned = T.unwords . T.words $ T.map (\c -> if c == ';' then '；' else c) raw
    in
        if T.null cleaned
            then "(no description)"
            else
                -- 先頭の括弧は取引コードとして読まれるため、空のコードを置いて摘要をそのまま残す
                if T.isPrefixOf "(" cleaned then "() " <> cleaned else cleaned


-- | タグの値：カンマと改行で終わってしまうため置き換える。
hledgerTagValue :: Text -> Text
hledgerTagValue =
    T.unwords
        . T.words
        . T.map
            ( \case
                ',' -> '、'
                '[' -> '［'
                ']' -> '］'
                c -> c
            )


-- Beancount 形式の出力（FR-INT-001） --------------------------------
--
-- 形式（beancount.github.io の Beancount Language Syntax、2026-12-24 確認）：
-- 科目名は 5 つの根（Assets・Liabilities・Equity・Income・Expenses）で始まる
-- コロン区切りで、各要素は英大文字か数字で始まり、英数字と - だけが使える。
-- 日本語の科目名はそのまま使えないため、科目コードを要素にし、名前は
-- open のメタデータに残す。取引は日付・状態記号（確定 *、下書き !）・
-- 引用符の摘要、明細は字下げして科目と符号付き金額。借方を正、貸方を負とし、
-- 金額は最小単位（JPY は円）の整数に通貨コードを付ける。
-- 取引先・メモ・owl の ID はメタデータに残す。貸借の合わない下書きは
-- Beancount が読めないため出さず、件数をコメントに明示する。

beancountExport :: ExportScope -> BookState -> Either ExportError ExportDocument
beancountExport scope state = do
    refusePartialScope scope
    entries <- traverse (beancountEntry state) included
    opens <- beancountOpens state included
    pure
        ExportDocument {
            documentKind = "beancount"
            , documentFormat = ExportBeancountFormat
            , documentTable = Nothing
            , documentJson = Nothing
            , documentText = Just (T.unlines (header <> opens <> [""] <> concat entries))
            , documentRows = Just (length included)
            , documentOmissions =
                [ OmissionHledgerDetails
                , OmissionDecisionRationale
                , OmissionRelations
                , OmissionEvidenceOriginals
                ]
            }
    where
        candidates =
            sortOn
                (\entry -> (accountingDate entry, entryId entry))
                [ entry
                | entry <- findPostedEntries (bookLedger state) <> findDraftEntries (bookLedger state)
                , inRange scope (accountingDate entry)
                ]
        (included, excluded) = partition balanced candidates
        balanced entry =
            sum [signedAmount line | line <- journalLines entry] == 0
                && not (null (journalLines entry))
        signedAmount line = case lineSide line of
            Debit -> minor (toMoney (lineAmount line))
            Credit -> negate (minor (toMoney (lineAmount line)))
        header =
            [ "; owl export beancount: a copy of the OWL ledger, not the original (FR-INT-003)"
            , "; plaintext, not encrypted. Amounts are signed minor units (JPY = yen); debit is positive."
            , "; account names are in the open metadata; the account element is the OWL account code."
            , "; drafts are marked ! and unbalanced drafts are excluded: "
                <> T.show (length excluded)
                <> " excluded"
            , "; omissions: decision rationale, relations, evidence originals (see owl export inspection)"
            , "option \"operating_currency\" \"JPY\""
            , ""
            ]


beancountRoot :: AccountType -> Text
beancountRoot = \case
    Asset -> "Assets"
    Liability -> "Liabilities"
    Equity -> "Equity"
    Income -> "Income"
    Account.Expense -> "Expenses"


beancountAccountName :: Account -> Text
beancountAccountName account = beancountRoot (accountType account) <> ":A" <> code account


beancountOpens :: BookState -> [JournalEntry] -> Either ExportError [Text]
beancountOpens state entries = case entries of
    [] -> pure []
    first : _ -> do
        accounts <-
            traverse
                ( \line ->
                    maybe
                        (Left (UnknownExportAccount (lineAccount line)))
                        Right
                        (findAccount (lineAccount line) (bookChart state))
                )
                (concatMap journalLines entries)
        pure
            [ line
            | account <- nubOrdOn accountId accounts
            , line <-
                [ dayText (accountingDate first)
                    <> " open "
                    <> beancountAccountName account
                    <> " JPY"
                , "  name: " <> beancountString (name account)
                , "  owl_account_code: " <> beancountString (code account)
                ]
            ]


beancountEntry :: BookState -> JournalEntry -> Either ExportError [Text]
beancountEntry state entry = do
    postings <- traverse (beancountPosting state) (journalLines entry)
    pure $
        [ dayText (accountingDate entry)
            <> statusMark
            <> " "
            <> beancountString (description entry)
        , "  owl_entry: " <> beancountString (idText (entryId entry))
        , "  owl_kind: " <> beancountString (entryKindCode (entryKind entry))
        , "  owl_status: " <> beancountString (entryStatusCode (entryStatus entry))
        ]
            <> concat postings
            <> [""]
    where
        statusMark = case entryStatus entry of
            Draft -> " !"
            Posted -> " *"


beancountPosting :: BookState -> JournalLine -> Either ExportError [Text]
beancountPosting state line = do
    account <-
        maybe
            (Left (UnknownExportAccount (lineAccount line)))
            Right
            (findAccount (lineAccount line) (bookChart state))
    subaccount <- case lineSubaccount line of
        Nothing -> Right Nothing
        Just subId ->
            maybe
                (Left (UnknownExportSubaccount subId))
                (Right . Just)
                (findSubaccount (lineAccount line) subId (bookChart state))
    counterparty <- case lineCounterparty line of
        Nothing -> Right Nothing
        Just counterpartyId' ->
            maybe
                (Left (UnknownExportCounterparty counterpartyId'))
                (Right . Just)
                (findCounterparty counterpartyId' (bookCounterparties state))
    let
        amount = toMoney (lineAmount line)
        signed = case lineSide line of
            Debit -> minor amount
            Credit -> negate (minor amount)
    pure $
        [ "  "
            <> beancountAccountName account
            <> "  "
            <> T.show signed
            <> " "
            <> currencyText amount
        ]
            <> ["    subaccount: " <> beancountString (subaccountName sub) | Just sub <- [subaccount]]
            <> [ "    counterparty: "
                    <> beancountString (counterpartyName (counterpartyContent cp))
               | Just cp <- [counterparty]
               ]
            <> ["    memo: " <> beancountString memo | Just memo <- [lineMemo line]]


-- | 引用符の文字列：引用符とバックスラッシュと改行を逃がす。
beancountString :: Text -> Text
beancountString raw =
    "\""
        <> T.concatMap
            ( \case
                '"' -> "\\\""
                '\\' -> "\\\\"
                '\n' -> " "
                '\r' -> " "
                c -> T.singleton c
            )
            raw
        <> "\""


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


advisorExport
    :: ExportFormat
    -> ExportScope
    -> Maybe AdvisorDocument
    -> BookState
    -> Either ExportError ExportDocument
advisorExport format scope specified state = do
    refusePartialScope scope
    case format of
        ExportHledgerFormat -> Left (UnsupportedExportFormat format)
        ExportBeancountFormat -> Left (UnsupportedExportFormat format)
        _ -> pure document
    where
        documentKind' = fromMaybe (defaultAdvisorDocument scope state) specified
        figures = advisorFigures scope documentKind' state
        reviews = needsReviewItems scope state
        omissions = [OmissionAdvisorMapping, OmissionEvidenceOriginals]
        sections =
            [ ("needs_review", ValueList reviews)
            , ("document", text (advisorDocumentCode documentKind'))
            , ("title", text (advisorDocumentTitle documentKind'))
            , ("notices", ValueList (map text advisorNotices))
            , ("taxpayer", taxpayerValue state)
            , ("offices", ValueList (map advisorOfficeValue offices))
            , ("figures", ValueList figures)
            , ("tax_assessments", ValueList (map taxAssessmentValue taxAssessments))
            ,
                ( "legal_rules"
                , ValueList
                    ( map
                        legalRuleValue
                        ( sortOn
                            (\rule -> (ruleIdText (ruleId rule), ruleVersionNumber (ruleVersion rule)))
                            (concatMap ruleSetRules (adoptedRuleSets (bookLegalRules state)))
                        )
                    )
                )
            , ("sources", ValueList (advisorSources documentKind'))
            ]
        document =
            ExportDocument {
                documentKind = "advisor"
                , documentFormat = format
                , documentTable = case format of
                    ExportCsv -> Just (tableOf advisorColumns figures)
                    _ -> Nothing
                , documentJson = case format of
                    ExportJson -> Just (envelope "advisor" scope omissions sections)
                    _ -> Nothing
                , documentText = case format of
                    ExportText -> Just (advisorText scope documentKind' reviews figures)
                    _ -> Nothing
                , documentRows = Just (length figures)
                , documentOmissions = omissions
                }
        offices = findAllOffices (bookOffices state)
        taxAssessments =
            sortOn
                taxAssessmentId
                [ assessment
                | assessment <- allTaxAssessments (bookTax state)
                , case taxTransactionDay (taxAssessmentInput assessment) of
                    Just day -> inRange scope day
                    Nothing -> isNothing (scopeFrom scope) && isNothing (scopeTo scope)
                ]


advisorNotices :: [Text]
advisorNotices =
    [ "not-a-filing-form"
    , "not-an-expert-guarantee"
    , "not-a-tax-authority-certification"
    , "field-mapping-undecided"
    , "optional-export-not-a-condition-of-any-operation"
    ]


advisorColumns :: [(Text, Text)]
advisorColumns =
    [ ("label", "項目")
    , ("account_code", "勘定科目コード")
    , ("account_type_label", "区分")
    , ("normal_side_label", "通常残高側")
    , ("normal_balance_yen", "金額（円）")
    , ("debit_minor", "借方合計（円）")
    , ("credit_minor", "貸方合計（円）")
    , ("net_minor", "借方−貸方（円）")
    , ("taxable_base_yen", "課税標準額（円）")
    , ("tax_amount_yen", "消費税額（円）")
    , ("deduction_yen", "控除税額（円）")
    , ("currency", "通貨")
    , ("needs_review_label", "要確認")
    , ("needs_review_reason", "要確認理由")
    , ("basis", "根拠")
    , ("derivation", "導出方法")
    , ("mapping_status_label", "申告書欄への対応")
    , ("figure_key", "項目キー")
    , ("account_type", "区分コード")
    , ("mapping_status", "対応状態コード")
    ]


advisorOfficeValue :: Office.Office -> ExportValue
advisorOfficeValue office =
    ValueObject
        [ ("id", text (idText (officeId office)))
        , ("name", text (officeName (officeContent office)))
        ,
            ( "address"
            , ValueObject
                [ ("postal_code", maybeText (postalCode address))
                , ("lines", ValueList (map text (toList (addressLines address))))
                ]
            )
        , ("primary", ValueBool (isPrimary office))
        ]
    where
        address = officeAddress (officeContent office)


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
            (IndividualBusiness, WhiteReturn) -> AdvisorIncomeExpense


{- | 数字の導出：確定仕訳だけを集計し、下書きは要確認に回す。
貸借対照表系の書類は範囲末日時点の残高、損益系は範囲内の増減、
消費税は記録された税務判定の集計（判定がない数字は作らない）。
各数字に構成要素（仕訳 ID・明細数）と導出方法を添える。
-}
advisorFigures :: ExportScope -> AdvisorDocument -> BookState -> [ExportValue]
advisorFigures scope document state = case document of
    AdvisorConsumptionTax -> consumptionFigures
    AdvisorBlueReturn -> balanceFigures <> flowFigures
    AdvisorIncomeExpense -> flowFigures
    AdvisorCorporateStatements -> balanceFigures <> flowFigures
    AdvisorAccountBreakdown -> breakdownFigures
    AdvisorBusinessOverview -> balanceFigures <> flowFigures
    where
        posted = findPostedEntries (bookLedger state)
        inScope entry = inRange scope (accountingDate entry)
        asOf entry = all (accountingDate entry <=) (scopeTo scope)
        openingTotals =
            Map.fromList
                [ (accountId account, totals)
                | (account, totals, _) <- totalsByAccount state (filter beforeScope posted)
                ]
        beforeScope entry = all (accountingDate entry <) (scopeFrom scope)
        accountFigures entries types =
            [ figureValue (formFieldOf account) (openingOf account) account totals entryIds
            | (account, totals, entryIds) <- totalsByAccount state entries
            , accountType account `elem` types
            ]
        openingOf account = case Map.lookup (accountId account) openingTotals of
            Nothing -> 0
            Just (debit, credit, _) -> case deriveNormalSide account of
                Debit -> debit - credit
                Credit -> credit - debit
        -- 欄の対応は、様式が対象とする 1 年分（1 月 1 日から 12 月 31 日）の範囲でだけ付ける
        formFieldOf account
            | document == AdvisorAccountBreakdown =
                findFormField AccountBreakdownForm (accountType account) (name account)
            | otherwise = do
                form <- case document of
                    AdvisorBlueReturn -> Just BlueReturnForm
                    AdvisorIncomeExpense -> Just IncomeExpenseForm
                    _ -> Nothing
                (from, to) <- (,) <$> scopeFrom scope <*> scopeTo scope
                let
                    (year, fromMonth, fromDay) = toGregorian from
                    (toYear, toMonth, toDay) = toGregorian to
                if coversYear year && (fromMonth, fromDay) == (1, 1) && (toYear, toMonth, toDay) == (year, 12, 31)
                    then findFormField form (accountType account) (name account)
                    else Nothing
        balanceFigures =
            accountFigures (filter asOf posted) [Asset, Liability, Equity]
                <> derivedFigures
                <> equityChangeFigures
        flowFigures = accountFigures (filter inScope posted) [Income, Account.Expense]
        breakdownFigures = accountFigures (filter asOf posted) [Asset, Liability, Equity, Income, Account.Expense]
        -- 利益は純資産の科目に記録されないため、貸借を合わせる派生の行として示す
        profitOf entries =
            sum
                [ case lineSide line of
                    Credit -> amount
                    Debit -> negate amount
                | entry <- entries
                , line <- journalLines entry
                , Just account <- [findAccount (lineAccount line) (bookChart state)]
                , accountType account `elem` [Income, Account.Expense]
                , let
                    amount = minor (toMoney (lineAmount line))
                ]
        retainedEarnings = profitOf (filter beforeScope posted)
        currentProfit = profitOf (filter inScope posted)
        derivedFigures
            | isNothing (scopeFrom scope) = []
            | otherwise =
                [ derivedFigure "derived:retained-earnings" "繰越利益（期首までの利益）" retainedEarnings retainedEarnings
                , derivedFigure "derived:current-profit" "当期純利益" 0 currentProfit
                ]
        derivedFigure :: Text -> Text -> Integer -> Integer -> ExportValue
        derivedFigure key label opening amount =
            ValueObject
                [ ("figure_key", text key)
                , ("label", text label)
                , ("account_code", ValueNull)
                , ("account_type", text "equity")
                , ("account_type_label", text "純資産")
                , ("normal_side_label", text "貸方")
                , ("normal_balance_yen", text (T.show amount))
                , ("opening_yen", text (T.show opening))
                , ("debit_minor", text "")
                , ("credit_minor", text "")
                , ("net_minor", text "")
                , ("taxable_base_yen", text "")
                , ("tax_amount_yen", text "")
                , ("deduction_yen", text "")
                , ("currency", text "JPY")
                , ("mapping_status", text "undecided")
                , ("form_field", text "")
                , ("mapping_status_label", text "未確定（推測で欄に当てはめていない）")
                , ("needs_review_label", text "なし")
                , ("needs_review_reason", text "")
                , ("basis", text "収益と費用の確定仕訳から導出")
                , ("derivation", text "利益は純資産の科目に記録されないため、貸借を合わせる派生の行として示す")
                ]
        equityChangeFigures
            | document /= AdvisorCorporateStatements || isNothing (scopeFrom scope) = []
            | otherwise =
                [ equityChangeFigure
                    ("account:" <> code account)
                    (name account)
                    (openingOf account)
                    (normalOf account totals)
                | (account, totals, _) <- totalsByAccount state (filter asOf posted)
                , accountType account == Equity
                ]
                    <> [ equityChangeFigure "derived:retained-earnings" "繰越利益剰余金" retainedEarnings retainedEarnings
                       , equityChangeFigure "derived:current-profit" "当期純利益" 0 currentProfit
                       ]
                    <> equityChangeDetails
        normalOf account (debit, credit, _) = case deriveNormalSide account of
            Debit -> debit - credit
            Credit -> credit - debit
        equityChangeFigure :: Text -> Text -> Integer -> Integer -> ExportValue
        equityChangeFigure key label opening closing =
            ValueObject
                [ ("figure_key", text ("equity-change:" <> key))
                , ("label", text ("純資産の変動：" <> label))
                , ("account_code", ValueNull)
                , ("account_type", text "equity")
                , ("account_type_label", text "純資産")
                , ("normal_side_label", text "貸方")
                , ("normal_balance_yen", text (T.show closing))
                , ("opening_yen", text (T.show opening))
                , ("increase_yen", text (T.show (max 0 (closing - opening))))
                , ("decrease_yen", text (T.show (max 0 (opening - closing))))
                , ("debit_minor", text "")
                , ("credit_minor", text "")
                , ("net_minor", text "")
                , ("taxable_base_yen", text "")
                , ("tax_amount_yen", text "")
                , ("deduction_yen", text "")
                , ("currency", text "JPY")
                , ("mapping_status", text "undecided")
                , ("form_field", text "")
                , ("mapping_status_label", text "未確定（推測で欄に当てはめていない）")
                , ("needs_review_label", text "なし")
                , ("needs_review_reason", text "")
                , ("basis", text "期首残高と対象期間内の確定仕訳から導出")
                , ("derivation", text "増加・減少は期末残高と期首残高の差。内訳は仕訳ごとの行で示す")
                ]
        equityChangeDetails =
            [ ValueObject
                [ ("figure_key", text ("equity-change-detail:" <> code account <> ":" <> idText (entryId entry)))
                ,
                    ( "label"
                    , text
                        ( "純資産の変動の内訳："
                            <> name account
                            <> " "
                            <> dayText (accountingDate entry)
                            <> " "
                            <> description entry
                        )
                    )
                , ("account_code", text (code account))
                , ("account_type", text "equity")
                , ("account_type_label", text "純資産")
                , ("normal_side_label", text "貸方")
                , ("normal_balance_yen", text (T.show change))
                , ("opening_yen", text "")
                , ("increase_yen", text (T.show (max 0 change)))
                , ("decrease_yen", text (T.show (max 0 (negate change))))
                , ("debit_minor", text "")
                , ("credit_minor", text "")
                , ("net_minor", text "")
                , ("taxable_base_yen", text "")
                , ("tax_amount_yen", text "")
                , ("deduction_yen", text "")
                , ("currency", text "JPY")
                , ("mapping_status", text "undecided")
                , ("form_field", text "")
                , ("mapping_status_label", text "未確定（推測で欄に当てはめていない）")
                , ("needs_review_label", text "なし")
                , ("needs_review_reason", text "")
                , ("basis", text ("構成仕訳 " <> idText (entryId entry)))
                , ("derivation", text "対象期間内の純資産科目の明細を仕訳ごとに集計")
                ]
            | entry <- filter inScope posted
            , (account, change) <- equityChangesOf entry
            , change /= 0
            ]
        equityChangesOf entry =
            Map.elems $
                Map.fromListWith
                    (\(a, x) (_, y) -> (a, x + y))
                    [ ( accountId account
                      ,
                          ( account
                          , case lineSide line of
                                Credit -> amount
                                Debit -> negate amount
                          )
                      )
                    | line <- journalLines entry
                    , Just account <- [findAccount (lineAccount line) (bookChart state)]
                    , accountType account == Equity
                    , let
                        amount = minor (toMoney (lineAmount line))
                    ]
        consumptionFigures =
            [ ValueObject
                [ ("figure_key", text ("tax:" <> category <> ":" <> rate))
                , ("label", text ("消費税判定の集計 " <> categoryLabel category <> " " <> rateLabel rate))
                , ("account_code", ValueNull)
                , ("account_type", text "consumption-tax-assessment")
                , ("account_type_label", text "消費税判定")
                , ("normal_side_label", text "")
                , ("normal_balance_yen", text "")
                , ("debit_minor", text "")
                , ("credit_minor", text "")
                , ("net_minor", text "")
                , ("taxable_base_yen", text (T.show taxableTotal))
                , ("tax_amount_yen", text (T.show taxTotal))
                , ("deduction_yen", text (T.show deductionTotal))
                , ("currency", text "JPY")
                , ("mapping_status", text "undecided")
                , ("mapping_status_label", text "未確定（推測で欄に当てはめていない）")
                ,
                    ( "needs_review_label"
                    , text (if reviewCount > 0 then "要確認" else "なし")
                    )
                ,
                    ( "needs_review_reason"
                    , text
                        ( if reviewCount > 0
                            then "要確認の税務判定が" <> T.show reviewCount <> "件含まれる"
                            else ""
                        )
                    )
                ,
                    ( "basis"
                    , text
                        ( "税務判定 "
                            <> T.show (length ids)
                            <> "件："
                            <> T.intercalate ";" (map idText ids)
                        )
                    )
                ,
                    ( "derivation"
                    , text "記録された税務判定だけを集計（判定がなければ数字を作らない）。課税標準額・消費税額・控除税額は判定に記録された額の合計。対象期間は取引日で判定し、取引日未記録の判定は含めない"
                    )
                ,
                    ( "basis_detail"
                    , ValueObject
                        [ ("assessment_ids", ValueList (map (text . idText) ids))
                        , ("needs_review_count", integer (fromIntegral reviewCount))
                        ]
                    )
                ]
            | ((category, rate), group) <- groupedAssessments
            , let
                taxableTotal = sum [minor amount | a <- group, Just amount <- [taxableAmount (taxAssessmentInput a)]]
                taxTotal = sum [minor amount | a <- group, Just amount <- [taxAmount (taxAssessmentInput a)]]
                deductionTotal =
                    sum
                        [ minor amount
                        | a <- group
                        , amount <- case taxAssessmentDeduction a of
                            DeductionEligible eligible -> [eligible]
                            DeductionPartial _ eligible -> [eligible]
                            _ -> []
                        ]
                ids = map taxAssessmentId group
                reviewCount = length (filter needsReview group)
            ]
        groupedAssessments =
            Map.toList $
                Map.fromListWith
                    (<>)
                    [ (
                          ( taxCategoryCode (taxCategory input)
                          , maybe "rate-unknown" rationalText (taxRate input)
                          )
                      , [assessment]
                      )
                    | assessment <- allTaxAssessments (bookTax state)
                    , let
                        input = taxAssessmentInput assessment
                    , case taxTransactionDay input of
                        Just day -> inRange scope day
                        Nothing -> isNothing (scopeFrom scope) && isNothing (scopeTo scope)
                    ]
        categoryLabel = \case
            "taxable" -> "課税"
            "non-taxable" -> "非課税"
            "not-subject-to-tax" -> "不課税"
            "export-exempt" -> "輸出免税"
            other -> other
        rateLabel rate
            | rate == "1/10" = "税率10%"
            | rate == "2/25" = "税率8%"
            | rate == "rate-unknown" = "税率未記録"
            | otherwise = "税率" <> rate


totalsByAccount
    :: BookState -> [JournalEntry] -> [(Account, (Integer, Integer, Int), [EntryId])]
totalsByAccount state entries =
    sortOn
        (\(account, _, _) -> code account)
        [ (account, totals, entryIds)
        | (accountId', (totals, entryIds)) <- Map.toList grouped
        , Just account <- [findAccount accountId' (bookChart state)]
        ]
    where
        grouped =
            Map.fromListWith
                merge
                [ ( lineAccount line
                  ,
                      (
                          ( if lineSide line == Debit then amount else 0
                          , if lineSide line == Credit then amount else 0
                          , 1
                          )
                      , [entryId entry]
                      )
                  )
                | entry <- entries
                , line <- journalLines entry
                , let
                    amount = minor (toMoney (lineAmount line))
                ]
        merge ((d1, c1, n1), ids1) ((d2, c2, n2), ids2) =
            ((d1 + d2, c1 + c2, n1 + n2), ids1 <> ids2)


figureValue
    :: Maybe FormField -> Integer -> Account -> (Integer, Integer, Int) -> [EntryId] -> ExportValue
figureValue formField opening account (debit, credit, lineCount) entryIds =
    ValueObject
        [ ("figure_key", text ("account:" <> code account))
        , ("label", text (name account))
        , ("account_code", text (code account))
        , ("account_type", text (T.toLower (T.pack (show (accountType account)))))
        , ("account_type_label", text (accountTypeLabel (accountType account)))
        , ("normal_side_label", text (sideLabel normalSide))
        , ("normal_balance_yen", text (T.show normalBalance))
        , ("opening_yen", text (T.show opening))
        , ("debit_minor", text (T.show debit))
        , ("credit_minor", text (T.show credit))
        , ("net_minor", text (T.show (debit - credit)))
        , ("taxable_base_yen", text "")
        , ("tax_amount_yen", text "")
        , ("deduction_yen", text "")
        , ("currency", text "JPY")
        , ("mapping_status", text (maybe "undecided" (const "mapped") formField))
        , ("form_field", text (maybe "" fieldLabel formField))
        ,
            ( "mapping_status_label"
            , text
                ( maybe
                    "未確定（推測で欄に当てはめていない）"
                    (\field -> fieldLabel field <> "（" <> fieldBasis field <> "）")
                    formField
                )
            )
        , ("needs_review_label", text "なし")
        , ("needs_review_reason", text "")
        ,
            ( "basis"
            , text
                ( "構成仕訳 "
                    <> T.show (length (Set.fromList entryIds))
                    <> "件、明細 "
                    <> T.show lineCount
                    <> "件："
                    <> T.intercalate ";" (map idText (Set.toList (Set.fromList entryIds)))
                )
            )
        ,
            ( "derivation"
            , text "確定仕訳のみ集計。金額は通常残高側を正（借方残高科目は借方−貸方、貸方残高科目は貸方−借方）"
            )
        ,
            ( "basis_detail"
            , ValueObject
                [ ("entry_ids", ValueList (map (text . idText) (Set.toList (Set.fromList entryIds))))
                , ("line_count", integer (fromIntegral lineCount))
                ]
            )
        ]
    where
        normalSide = deriveNormalSide account
        normalBalance = case normalSide of
            Debit -> debit - credit
            Credit -> credit - debit


accountTypeLabel :: AccountType -> Text
accountTypeLabel = \case
    Asset -> "資産"
    Liability -> "負債"
    Equity -> "純資産"
    Income -> "収益"
    Account.Expense -> "費用"


advisorText :: ExportScope -> AdvisorDocument -> [ExportValue] -> [ExportValue] -> Text
advisorText scope document reviews figures =
    T.unlines $
        [ advisorDocumentTitle document
        , "書類コード：" <> advisorDocumentCode document
        , "対象期間："
            <> maybe "指定なし" dayText (scopeFrom scope)
            <> " 〜 "
            <> maybe "指定なし" dayText (scopeTo scope)
            <> "（貸借対照表系は対象期間終了日時点の残高、損益系は対象期間内の増減、消費税は取引日が対象期間内の判定）"
        , "注記：申告書そのものではなく、専門家の保証・税務当局の認定でもありません。申告書の欄への対応は未確定です。"
        , "要確認：" <> T.show (length reviews) <> "件"
        ]
            <> map reviewLine reviews
            <> ["数字（単位：円、金額は通常残高側を正、申告書欄への対応は未確定）："]
            <> map figureLine figures
    where
        reviewLine = \case
            ValueObject pairs ->
                "  - "
                    <> T.intercalate
                        " "
                        [ fromMaybe "" (textOf "kind" pairs)
                        , fromMaybe "" (textOf "id" pairs)
                        , fromMaybe "" (textOf "reason" pairs)
                        ]
            _ -> "  -"
        figureLine = \case
            ValueObject pairs ->
                "  "
                    <> fromMaybe "" (textOf "account_code" pairs)
                    <> " "
                    <> fromMaybe "" (textOf "label" pairs)
                    <> " 金額 "
                    <> fromMaybe "" (textOf "normal_balance_yen" pairs)
                    <> "円（借方合計 "
                    <> fromMaybe "" (textOf "debit_minor" pairs)
                    <> "円、貸方合計 "
                    <> fromMaybe "" (textOf "credit_minor" pairs)
                    <> "円）"
                    <> ( case textOf "taxable_base_yen" pairs of
                            Just base
                                | not (T.null base) ->
                                    " 課税標準額 "
                                        <> base
                                        <> "円、消費税額 "
                                        <> fromMaybe "" (textOf "tax_amount_yen" pairs)
                                        <> "円、控除税額 "
                                        <> fromMaybe "" (textOf "deduction_yen" pairs)
                                        <> "円"
                            _ -> ""
                       )
            _ -> ""
        textOf key pairs = case lookup key pairs of
            Just (ValueText value) -> Just value
            _ -> Nothing


-- 税務調査向け一式に同梱する人間向けの表 -----------------------------------
--
-- 仕訳帳・総勘定元帳・試算表・貸借対照表・損益計算書を、対象期間で
-- 一貫して組み立てる。貸借対照表は対象期間終了日時点、損益計算書は
-- 対象期間内、試算表は対象期間終了日時点の借方・貸方合計と残高。
-- 金額は通常残高側を正とする。

statementTables :: ExportScope -> BookState -> Either ExportError [(Text, ExportTable)]
statementTables scope state = do
    journal <- journalRows scope state
    pure
        [ ("01_仕訳帳.csv", tableOf journalColumns journal)
        , ("02_総勘定元帳.csv", tableOf ledgerColumns ledgerRows)
        , ("03_試算表.csv", tableOf trialColumns trialRows)
        ,
            ( "04_貸借対照表.csv"
            , tableOf
                statementColumns
                (statementRows [Asset, Liability, Equity] asOfEntries <> derivedStatementRows)
            )
        , ("05_損益計算書.csv", tableOf statementColumns (statementRows [Income, Account.Expense] inPeriodEntries))
        ]
    where
        posted = findPostedEntries (bookLedger state)
        asOfEntries =
            [entry | entry <- posted, all (accountingDate entry <=) (scopeTo scope)]
        inPeriodEntries = [entry | entry <- posted, inRange scope (accountingDate entry)]
        ledgerColumns =
            [ ("account_code", "勘定科目コード")
            , ("account_name", "勘定科目名")
            , ("accounting_date", "会計日")
            , ("journal_id", "仕訳ID")
            , ("description", "摘要")
            , ("counterparty_name", "取引先名")
            , ("debit_amount_yen", "借方金額（円）")
            , ("credit_amount_yen", "貸方金額（円）")
            , ("running_balance_yen", "残高（円）")
            , ("normal_side_label", "通常残高側")
            , ("tax_treatment_label", "消費税区分")
            , ("evidence_file_names", "証憑ファイル名")
            , ("derivation", "導出方法")
            ]
        ledgerRows =
            concatMap accountLedgerRows (totalsByAccount state inPeriodEntries)
            where
                accountLedgerRows (account, _, _) =
                    snd (foldl' step (0, []) linesOfAccount)
                    where
                        linesOfAccount =
                            sortOn
                                (\(entry, line) -> (accountingDate entry, entryId entry, lineNo line))
                                [ (entry, line)
                                | entry <- inPeriodEntries
                                , line <- journalLines entry
                                , lineAccount line == accountId account
                                ]
                        normal = deriveNormalSide account
                        step (balance, rows) (entry, line) =
                            let
                                amount = minor (toMoney (lineAmount line))
                                delta =
                                    if lineSide line == normal then amount else negate amount
                                balance' = balance + delta
                                counterpartyLabel = do
                                    counterpartyId' <- lineCounterparty line
                                    counterparty <-
                                        findCounterparty counterpartyId' (bookCounterparties state)
                                    pure (counterpartyName (counterpartyContent counterparty))
                                tags = effectiveTags (bookManagement state) entry line
                            in
                                ( balance'
                                , rows
                                    <> [ ValueObject
                                            [ ("account_code", text (code account))
                                            , ("account_name", text (name account))
                                            , ("accounting_date", text (dayText (accountingDate entry)))
                                            , ("journal_id", text (idText (entryId entry)))
                                            , ("description", text (description entry))
                                            , ("counterparty_name", maybeText counterpartyLabel)
                                            ,
                                                ( "debit_amount_yen"
                                                , if lineSide line == Debit then text (T.show amount) else text ""
                                                )
                                            ,
                                                ( "credit_amount_yen"
                                                , if lineSide line == Credit then text (T.show amount) else text ""
                                                )
                                            , ("running_balance_yen", text (T.show balance'))
                                            , ("normal_side_label", text (sideLabel normal))
                                            ,
                                                ( "tax_treatment_label"
                                                , maybeText (taxTreatmentLabel . lineTaxTreatment <$> tagTax tags)
                                                )
                                            , ("evidence_file_names", text "")
                                            ,
                                                ( "derivation"
                                                , text "対象期間内の確定仕訳を会計日順に並べ、残高は通常残高側を正として累計（期首残高は含まない）"
                                                )
                                            ]
                                       ]
                                )
        trialColumns =
            [ ("account_code", "勘定科目コード")
            , ("account_name", "勘定科目名")
            , ("account_type_label", "区分")
            , ("normal_side_label", "通常残高側")
            , ("debit_total_yen", "借方合計（円）")
            , ("credit_total_yen", "貸方合計（円）")
            , ("balance_yen", "残高（円）")
            , ("basis", "根拠")
            , ("derivation", "導出方法")
            ]
        trialRows =
            [ ValueObject
                [ ("account_code", text (code account))
                , ("account_name", text (name account))
                , ("account_type_label", text (accountTypeLabel (accountType account)))
                , ("normal_side_label", text (sideLabel (deriveNormalSide account)))
                , ("debit_total_yen", text (T.show debit))
                , ("credit_total_yen", text (T.show credit))
                ,
                    ( "balance_yen"
                    , text
                        ( T.show
                            ( case deriveNormalSide account of
                                Debit -> debit - credit
                                Credit -> credit - debit
                            )
                        )
                    )
                ,
                    ( "basis"
                    , text ("構成仕訳明細 " <> T.show lineCount <> "件")
                    )
                ,
                    ( "derivation"
                    , text "対象期間終了日時点までの確定仕訳の借方・貸方合計。残高は通常残高側を正"
                    )
                ]
            | (account, (debit, credit, lineCount), _) <- totalsByAccount state asOfEntries
            ]
        statementColumns =
            [ ("account_code", "勘定科目コード")
            , ("account_name", "勘定科目名")
            , ("account_type_label", "区分")
            , ("normal_side_label", "通常残高側")
            , ("amount_yen", "金額（円）")
            , ("debit_total_yen", "借方合計（円）")
            , ("credit_total_yen", "貸方合計（円）")
            , ("basis", "根拠")
            , ("derivation", "導出方法")
            ]
        -- 利益は純資産の科目に記録されないため、貸借を合わせる派生の行として示す
        derivedStatementRows
            | isNothing (scopeFrom scope) = []
            | otherwise =
                [ derivedRow "繰越利益（期首までの利益）" (profitOf (filter beforeScope posted))
                , derivedRow "当期純利益" (profitOf inPeriodEntries)
                ]
            where
                beforeScope entry = all (accountingDate entry <) (scopeFrom scope)
                profitOf entries =
                    sum
                        [ case lineSide line of
                            Credit -> amount
                            Debit -> negate amount
                        | entry <- entries
                        , line <- journalLines entry
                        , Just account <- [findAccount (lineAccount line) (bookChart state)]
                        , accountType account `elem` [Income, Account.Expense]
                        , let
                            amount = minor (toMoney (lineAmount line))
                        ]
                derivedRow label amount =
                    ValueObject
                        [ ("account_code", text "")
                        , ("account_name", text label)
                        , ("account_type_label", text "純資産")
                        , ("normal_side_label", text "貸方")
                        , ("amount_yen", text (T.show amount))
                        , ("debit_total_yen", text "")
                        , ("credit_total_yen", text "")
                        , ("basis", text "収益と費用の確定仕訳から導出")
                        , ("derivation", text "対象期間終了日時点の残高。金額は通常残高側を正")
                        ]
        statementRows types entries =
            [ ValueObject
                [ ("account_code", text (code account))
                , ("account_name", text (name account))
                , ("account_type_label", text (accountTypeLabel (accountType account)))
                , ("normal_side_label", text (sideLabel normal))
                ,
                    ( "amount_yen"
                    , text
                        ( T.show
                            ( case normal of
                                Debit -> debit - credit
                                Credit -> credit - debit
                            )
                        )
                    )
                , ("debit_total_yen", text (T.show debit))
                , ("credit_total_yen", text (T.show credit))
                , ("basis", text ("構成仕訳明細 " <> T.show lineCount <> "件"))
                ,
                    ( "derivation"
                    , text
                        ( if types == [Asset, Liability, Equity]
                            then "対象期間終了日時点の残高。金額は通常残高側を正"
                            else "対象期間内の増減。金額は通常残高側を正"
                        )
                    )
                ]
            | (account, (debit, credit, lineCount), _) <- totalsByAccount state entries
            , accountType account `elem` types
            , let
                normal = deriveNormalSide account
            ]
