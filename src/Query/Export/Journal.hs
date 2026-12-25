-- | 仕訳明細の出力（FR-EXP-002）
module Query.Export.Journal
    ( journalColumns
    , journalExport
    , journalRows
    , findEvidenceIn
    )
where

import Data.List (sortOn)
import Data.Maybe (isNothing, mapMaybe)
import Data.Text (Text)

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T

import Domain.Book
    ( BookState
    , bookChart
    , bookCounterparties
    , bookDecisions
    , bookEvidence
    , bookLedger
    , bookManagement
    )
import Domain.Book.Account
    ( AccountType (Income)
    , Side (..)
    , accountType
    , code
    , deriveSubtree
    , findAccount
    , findSubaccount
    , name
    , subaccountCode
    , subaccountName
    )
import Domain.Decision (findDecision)
import Domain.Evidence
    ( Evidence
    , LinkStatus (..)
    , artifactOriginalName
    , evidenceId
    , findAllEvidence
    , findAllLinks
    , linkStatus
    , linkSubject
    , linkedEvidence
    , originalArtifact
    )
import Domain.Ledger.Journal
    ( EntryStatus (..)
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
    , originDecisions
    , originEntry
    , postingKey
    , reversedBy
    )
import Domain.Management
    ( departmentContent
    , departmentName
    , effectiveTags
    , findDepartment
    )
import Domain.Management.Tags (LineTags (..), LineTax (..), taxAmountOf)
import Domain.Master.Counterparty (CounterpartyInput (..), counterpartyContent, findCounterparty)
import Domain.Shared.Money (Money (..), minor, toMoney)
import Query.Export.Decision
import Query.Export.Document
import Query.Export.JournalWord
import Query.Export.Origin
import Query.Export.Value

import Domain.Book.Account qualified as Account
import Domain.Evidence qualified as Evidence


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
            Just root -> Just (deriveSubtree root (bookChart state))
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
                    , ("related_entry_id", maybeText (idText <$> originEntry (origin entry)))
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


findEvidenceIn :: BookState -> Evidence.EvidenceId -> Maybe Evidence
findEvidenceIn state evidenceId' =
    case [e | e <- findAllEvidence (bookEvidence state), evidenceId e == evidenceId'] of
        e : _ -> Just e
        [] -> Nothing
