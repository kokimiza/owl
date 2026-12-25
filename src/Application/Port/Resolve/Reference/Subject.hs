-- | 種類を接頭辞で決める参照：関連付けの対象・照合の対象・説明の起点・方針と法令の規則の版（設計書 11.3）。
module Application.Port.Resolve.Reference.Subject
    ( resolveStatementItem
    , resolveSubject
    , resolveNodeRef
    , resolvePolicyRef
    , resolveLegalRule
    , resolveTxId
    )
where

import Data.Text (Text)
import Text.Read (readMaybe)

import Data.Map.Strict qualified as Map
import Data.Text qualified as T

import Application.Port.Resolve.Error
import Application.Port.Resolve.Reference.Among
import Application.Port.Resolve.Reference.Ledger
import Application.Port.Resolve.Reference.Master
import Application.Port.Resolve.Reference.Source
import Domain.Book
    ( BookState
    , bookAssessments
    , bookAssets
    , bookChart
    , bookClearing
    , bookClosings
    , bookCounterparties
    , bookDecisions
    , bookEvidence
    , bookFacts
    , bookIngestion
    , bookJournalTemplates
    , bookLedger
    , bookLegalRules
    , bookOffices
    , bookPolicies
    , bookReconciliation
    , bookReports
    )
import Domain.Book.Account (findAllAccounts, subaccountId, subaccountsOf)
import Domain.Ingestion (ObservationId)
import Domain.LegalRule (LegalRuleRef, findAdoptedRule, mkRuleId, mkRuleVersion, ruleRef)
import Domain.Policy (findPolicyVersion)
import Domain.Shared.Id (Id, Kind (..), LineId (..), PolicyRef (..), mkPolicyId)
import Domain.Shared.Ref (EntityRef (..))
import Query.Traceability (NodeRef (..))


-- | 照合の対象：明細の観測情報（@OBS-@）または帳簿の仕訳明細（@JE-xxxxxxxx/n@）。
resolveStatementItem :: BookState -> Text -> Either [RequestError] (Either ObservationId LineId)
resolveStatementItem state text = case T.takeWhile (/= '-') text of
    "OBS" -> Left <$> resolveObservation (bookIngestion state) text
    "JE" -> Right <$> resolveLine (bookLedger state) text
    _ -> Left [WrongReferenceKind text]


-- | 証憑の関連付けなどの対象。接頭辞で種類を決める。
resolveSubject :: BookState -> Text -> Either [RequestError] EntityRef
resolveSubject state text = case T.takeWhile (/= '-') text of
    "EVT" -> RefFact <$> resolveFact (bookFacts state) text
    "ASM" -> RefAssessment <$> resolveAssessment (bookAssessments state) text
    "DEC" -> RefDecision <$> resolveDecision (bookDecisions state) text
    "JE"
        | "/" `T.isInfixOf` text -> RefLine <$> resolveLine (bookLedger state) text
        | otherwise -> RefJournal <$> resolveEntry (bookLedger state) text
    _ -> Left [WrongReferenceKind text]


{- | 説明系の照会（trace・graph・explain）の起点。接頭辞で種類を決め、
方針は @名前\@版@、勘定科目はコード・名称・@AC-…@ でも指定できる（設計書 11.3）。
曖昧な省略形は候補を示して拒否する。
-}
resolveNodeRef :: BookState -> Text -> Either [RequestError] NodeRef
resolveNodeRef state raw
    | "@" `T.isInfixOf` text = EntityNode . RefPolicy <$> resolvePolicyRef state text
    | otherwise = case T.takeWhile (/= '-') text of
        "EVD" -> entity RefEvidence (resolveEvidence (bookEvidence state) text)
        "OBS" -> entity RefObservation (resolveObservation (bookIngestion state) text)
        "EVT" -> entity RefFact (resolveFact (bookFacts state) text)
        "ASM" -> entity RefAssessment (resolveAssessment (bookAssessments state) text)
        "DEC" -> entity RefDecision (resolveDecision (bookDecisions state) text)
        "JE"
            | "/" `T.isInfixOf` text -> entity RefLine (resolveLine (bookLedger state) text)
            | otherwise -> entity RefJournal (resolveEntry (bookLedger state) text)
        "CLR" -> entity RefClearing (resolveClearing (bookClearing state) text)
        "REC" -> entity RefReconciliation (resolveReconciliation (bookReconciliation state) text)
        "AST" -> entity RefResource (resolveResource (bookAssets state) text)
        "IMP" -> entity RefImport (resolveImport (bookIngestion state) text)
        "AC" -> entity RefAccount (resolveAccountAny state text)
        "CLS" -> entity RefClose (resolveClose (bookClosings state) text)
        "RPT" -> entity RefReport (resolveReport (bookReports state) text)
        "OFF" -> entity RefOffice (resolveOffice (bookOffices state) text)
        "CP" -> entity RefCounterparty (resolveCounterparty (bookCounterparties state) text)
        "TPL" -> TemplateNodeRef <$> resolveJournalTemplate (bookJournalTemplates state) text
        "SUB" -> entity RefSubaccount (resolveAmong subaccountIds text)
        _ -> entity RefAccount (resolveAccountAny state text)
    where
        text = T.strip raw
        entity wrap = fmap (EntityNode . wrap)
        subaccountIds =
            [ subaccountId sub
            | account <- findAllAccounts (bookChart state)
            , sub <- Map.elems (subaccountsOf account)
            ]


resolvePolicyRef :: BookState -> Text -> Either [RequestError] PolicyRef
resolvePolicyRef state text =
    case T.breakOnEnd "@" text of
        (stem, digits)
            | Just policyId <- mkPolicyId (T.dropEnd 1 stem)
            , Just version <- readMaybe (T.unpack digits) ->
                let
                    ref = PolicyRef policyId version
                in
                    case findPolicyVersion ref (bookPolicies state) of
                        Just _ -> Right ref
                        Nothing -> Left [UnknownReference text]
            | otherwise -> Left [MalformedReference text]


-- | 帳簿が採用した法令の規則を @\<規則\>\@\<版\>@ で引く。
resolveLegalRule :: BookState -> Text -> Either [RequestError] LegalRuleRef
resolveLegalRule state text =
    case (,) <$> mkRuleId (T.dropEnd 1 name) <*> (readMaybe (T.unpack digits) >>= mkRuleVersion) of
        Nothing -> Left [MalformedReference text]
        Just (rule, version) ->
            maybe
                (Left [UnknownReference text])
                (Right . ruleRef)
                (findAdoptedRule rule version (bookLegalRules state))
    where
        (name, digits) = T.breakOnEnd "@" text


-- | Tx の識別子（@TX-…@ または省略形）を既知の Tx の中から解決する。
resolveTxId :: [Id 'KTx] -> Text -> Either [RequestError] (Id 'KTx)
resolveTxId known raw = resolveAmong known (T.strip raw)
