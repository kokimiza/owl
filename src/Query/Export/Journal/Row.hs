-- | 仕訳の明細ごとの行と、要確認の理由・根拠（設計書 10.4、FR-EXP-002）。
module Query.Export.Journal.Row
    ( journalRows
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
    , bookOffices
    )
import Domain.Book.Account
    ( Side (..)
    , accountType
    , code
    , deriveSubtree
    , findAccount
    , findSubaccount
    , isProfitAndLoss
    , name
    , subaccountCode
    , subaccountName
    )
import Domain.Decision (findDecision)
import Domain.Evidence
    ( LinkStatus (..)
    , artifactOriginalName
    , findAllLinks
    , findEvidence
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
    ( Dimension (..)
    , DimensionValue (..)
    , departmentContent
    , departmentName
    , effectiveTags
    , findDepartment
    , findDimension
    )
import Domain.Management.Tags
    ( AppliedRate (..)
    , DimensionId
    , DimensionValueId
    , LineTags (..)
    , LineTax (..)
    , registrationCheckedOn
    , registrationNumber
    , taxAmountOf
    , taxRateOf
    , unconfirmedItems
    )
import Domain.Master.Counterparty
    ( CounterpartyInput (..)
    , counterpartyContent
    , findCounterparty
    , registrationNumberText
    )
import Domain.Master.Office (findOffice, officeContent, officeName)
import Domain.Shared.Money (Money (..), minor, toMoney)
import Query.Export.Decision
import Query.Export.Document
import Query.Export.JournalWord
import Query.Export.Origin
import Query.Export.Value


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
                -- 今の名前で示す（見つからなければ識別子）
                assigned =
                    [ (d, v, findDimension d (bookManagement state))
                    | (d, v) <- Map.toList (tagCustom tags)
                    ]
                reviewReasons =
                    ["下書きのため未確定" | entryStatus entry == Draft]
                        <> ["証憑が関連付けられていない" | null evidence]
                        <> [ "消費税区分が未記録"
                           | isNothing tax
                           , isProfitAndLoss (accountType account)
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
                        , maybeText (taxTreatmentLabel <$> tax)
                        )
                    , ("tax_rate", maybeText (percentText <$> (tax >>= taxRateOf)))
                    , ("tax_rate_basis", maybeText (rateBasisLabel . rateBasis <$> (tax >>= lineTaxRate)))
                    ,
                        ( "tax_inclusive_label"
                        , maybeText
                            (maybe "未確認" (\inclusive -> if inclusive then "税込" else "税抜") . lineTaxInclusive <$> tax)
                        )
                    ,
                        ( "tax_amount_yen"
                        , maybeText
                            (T.show <$> (tax >>= (`taxAmountOf` minor amount)))
                        )
                    ,
                        ( "tax_unconfirmed_label"
                        , maybeText (T.intercalate "、" . map taxItemLabel . (`unconfirmedItems` minor amount) <$> tax)
                        )
                    ,
                        ( "party_registration_number"
                        , maybeText (registrationNumberText <$> (tax >>= registrationNumber . lineTaxRegistration))
                        )
                    , ("party_registration_label", maybeText (registrationLabel . lineTaxRegistration <$> tax))
                    , ("party_registration_checked_on", maybeDay (tax >>= registrationCheckedOn . lineTaxRegistration))
                    , ("department_id", maybeText (idText <$> tagDepartment tags))
                    , ("department_name", maybeText departmentLabel)
                    , ("office_id", maybeText (idText <$> tagOffice tags))
                    ,
                        ( "office_name"
                        , maybeText
                            (officeName . officeContent <$> (tagOffice tags >>= flip findOffice (bookOffices state)))
                        )
                    , ("dimensions", ValueList (map dimensionObject assigned))
                    , ("dimension_labels", ValueList (map (text . dimensionLabel) assigned))
                    ,
                        ( "evidence_file_names"
                        , ValueList
                            [ text (artifactOriginalName (originalArtifact e))
                            | evidenceId' <- evidence
                            , Just e <- [findEvidence evidenceId' (bookEvidence state)]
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
                                       , Just e <- [findEvidence evidenceId' (bookEvidence state)]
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


-- | 明細に割り当てた分析軸の値：軸と値の識別子・名前・コード。
dimensionObject :: (DimensionId, DimensionValueId, Maybe Dimension) -> ExportValue
dimensionObject (d, v, dimension) =
    ValueObject
        [ ("dimension_id", text (idText d))
        , ("dimension_name", maybeText (dimensionName <$> dimension))
        , ("value_id", text (idText v))
        , ("value_code", maybeText (valueCode <$> value))
        , ("value_name", maybeText (valueName <$> value))
        ]
    where
        value = dimension >>= Map.lookup v . dimensionValues


-- | 表での書き方（@軸=コード 名称@）。
dimensionLabel :: (DimensionId, DimensionValueId, Maybe Dimension) -> Text
dimensionLabel (d, v, dimension) =
    maybe (idText d) dimensionName dimension
        <> "="
        <> maybe
            (idText v)
            (\value -> valueCode value <> " " <> valueName value)
            (dimension >>= Map.lookup v . dimensionValues)
