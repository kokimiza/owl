-- | 種類を接頭辞で決める参照：関連付けの対象・照合の対象・方針と法令の規則の版（設計書 11.3）。
module Application.Port.Resolve.Reference.Subject
    ( resolveStatementItem
    , resolveSubject
    , resolvePolicyRef
    , resolveLegalRule
    , resolveTxId
    )
where

import Data.Text (Text)
import Text.Read (readMaybe)

import Data.Text qualified as T

import Application.Port.Resolve.Error
import Application.Port.Resolve.Reference.Among
import Application.Port.Resolve.Reference.Ledger
import Application.Port.Resolve.Reference.Source
import Domain.Book
    ( BookState
    , bookAssessments
    , bookDecisions
    , bookFacts
    , bookIngestion
    , bookLedger
    , bookLegalRules
    , bookPolicies
    )
import Domain.Ingestion (ObservationId)
import Domain.LegalRule (LegalRuleRef, findAdoptedRule, mkRuleId, mkRuleVersion, ruleRef)
import Domain.Policy (findPolicyVersion)
import Domain.Shared.Id (Id, Kind (..), LineId (..), PolicyRef (..), mkPolicyId)
import Domain.Shared.Ref (EntityRef (..))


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
