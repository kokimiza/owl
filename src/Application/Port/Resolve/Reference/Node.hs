module Application.Port.Resolve.Reference.Node (resolveNodeRef) where

import Data.Text (Text)

import Data.Map.Strict qualified as Map
import Data.Text qualified as T

import Application.Port.Resolve.Error
import Application.Port.Resolve.Reference
import Application.Port.Resolve.Reference.Among
import Application.Port.Resolve.Reference.Subject (resolvePolicyRef)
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
    , bookOffices
    , bookReconciliation
    , bookReports
    )
import Domain.Book.Account (findAllAccounts, subaccountId, subaccountsOf)
import Domain.Shared.Ref (EntityRef (..))
import Query.Traceability (NodeRef (..))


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
