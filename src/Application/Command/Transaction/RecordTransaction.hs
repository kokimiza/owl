{- | 取引情報と仕訳明細表の一括記録（要件 7.1, UX-018）。

経済的事実・会計判断・仕訳は別々の記録として作られ、事実 → 判断 → 仕訳の由来が残る。
証憑は事実へ結び、消込対象は同じ Tx の後段で消込として記録する。
取引としてのまとまりの規則と、判断・仕訳・消込の検証はすべてドメインが行う。
-}
module Application.Command.Transaction.RecordTransaction
    ( recordTransaction
    )
where

import Control.Applicative ((<|>))
import Data.Bifunctor (first)
import Data.Containers.ListUtils (nubOrd)
import Data.Foldable (toList)
import Data.Maybe (catMaybes)
import Data.Text (Text)
import Data.Time.Clock (UTCTime (..))

import Data.List.NonEmpty qualified as NE
import Data.Map.Strict qualified as Map
import Data.Text qualified as T

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Application.Port.Resolve.Error (RequestError (..), Resolving, lineTaxProblem, resolved)
import Application.Port.Resolve.Input (AxisRequest (..), TagRequest (..), resolveLineTags)
import Application.Port.Resolve.Reference
import Application.Port.Resolve.Value
import Application.Port.Transaction.RecordTransaction
import Domain.Book
    ( BookCommand (..)
    , BookState
    , bookChart
    , bookCounterparties
    , bookDecisions
    , bookEvidence
    , bookFacts
    , bookLedger
    , bookLegalRules
    )
import Domain.Book.TransactionService
import Domain.Management.Tags
    ( LineTags (..)
    , LineTax (..)
    , PartyRegistration (RegistrationUnconfirmed)
    , registrationOnFile
    )
import Domain.Shared.Reason (Reason)
import Domain.Shared.Text (isBlank)
import Domain.Shared.Validation (failure, toEither)
import Domain.Tax.LineRateService (decideLineTax)

import Domain.Ledger.Journal qualified as Journal
import Domain.Master.Counterparty qualified as Counterparty


-- | 取引先の名称を識別子へ替える前の明細。名称は、同じ Tx で取引先を登録してから識別子になる。
data ResolvedLine = ResolvedLine {
    counterpartyText :: Maybe Text
    , lineBeforeParty :: Journal.LineInput
    }


recordTransaction
    :: CommandEnv
    -> BookState
    -> RecordTransactionRequest
    -> Either AppError (Committed RecordTransactionResponse)
recordTransaction env state request = do
    (inputs, recordReason, decisionReason, evidence, known, settled) <-
        requested
            ( (,,,,,)
                <$> traverse resolveTxLine (rtLines request)
                <*> recordReasonOf
                <*> traverse (resolved . resolveReason "reason") (present (rtReason request))
                <*> traverse (resolved . resolveEvidence (bookEvidence state)) (rtEvidence request)
                <*> traverse knownParty partyNames
                <*> traverse resolveSettled (rtClearings request)
                <* settledLinesAllowed
            )
    let
        fact = freshId 1 env
        decision = freshId 2 env
        entry = freshId 3 env
        -- 名称に一致する取引先がなければ、同じ Tx で登録して参照する（設計書 6.23.2）
        unknownNames = [name | (name, Nothing) <- known]
        partyBase = 4 + length evidence
        newParties = zip unknownNames [freshId (partyBase + i) env | i <- [0 ..]]
        partyOf = Map.fromList ([(name, existing) | (name, Just existing) <- known] <> newParties)
        partyFor name = name >>= flip Map.lookup partyOf
        -- 取引先のマスタにある登録番号と、その確認日を写す
        withParty party line =
            line {
                Journal.liCounterparty = party
                , Journal.liTags = (Journal.liTags line) {tagTax = onFile party <$> tagTax (Journal.liTags line)}
                }
        onFile party tax =
            tax {
                lineTaxRegistration =
                    maybe
                        RegistrationUnconfirmed
                        (registrationOnFile . Counterparty.counterpartyContent)
                        (party >>= (`Counterparty.findCounterparty` bookCounterparties state))
                }
        registration =
            [ WriteCounterparty (Counterparty.RegisterCounterparty newId (Counterparty.namedCounterparty name))
            | (name, newId) <- newParties
            ]
        ids =
            TransactionIds {
                newFact = fact
                , newDecision = decision
                , newEntry = entry
                , newLinks = [freshId (3 + i) env | i <- [1 ..]]
                , newClearings = [freshId (partyBase + length unknownNames + i) env | i <- [0 ..]]
                }
        input =
            TransactionInput {
                transactionKind = rtKind request
                , transactionDate = rtDate request
                , transactionDescription = rtDescription request
                , transactionCounterparty = partyFor (rtCounterparty request)
                , transactionLines =
                    (\line -> withParty (partyFor (counterpartyText line)) (lineBeforeParty line))
                        <$> inputs
                , transactionTreatment = rtTreatment request
                , transactionDecisionReason = decisionReason
                , transactionRecordReason = recordReason
                , transactionEvidence = evidence
                , transactionSettled = settled
                , transactionPosted = rtPost request
                }
    committed <-
        commitCommands env state . NE.prependList registration $
            recordTransactionCommands
                ids
                (factKnowledge env Nothing)
                (recordedBy env)
                (utctDay (envRecordedAt env))
                input
    pure $
        respond committed $ \after ->
            RecordTransactionResponse
                (displayFactIn (bookFacts after) fact)
                (displayDecisionIn (bookDecisions after) decision)
                (displayEntryIn (bookLedger after) entry)
                (rtPost request)
    where
        present = (>>= \value -> if isBlank value then Nothing else Just (T.strip value))
        effectiveName line = present (tlCounterparty line) <|> present (rtCounterparty request)
        partyNames =
            nubOrd (catMaybes (present (rtCounterparty request) : map effectiveName (toList (rtLines request))))
        knownParty name = (name,) <$> resolved (findCounterpartyByIdOrName (bookCounterparties state) name)
        recordReasonOf :: Resolving Reason
        recordReasonOf = case present (rtRecordReason request) of
            Just reason -> resolved (resolveReason "recordReason" reason)
            Nothing
                | isRecordReasonRequired (rtPost request) (not (null (rtEvidence request))) ->
                    failure [EmptyReason "recordReason"]
                | otherwise -> resolved (resolveReason "recordReason" "取引入力画面から記録")
        resolveTxLine line =
            ( \(account, subaccount) amount tags tax ->
                ResolvedLine (effectiveName line) $
                    Journal.LineInput {
                        Journal.liAccount = account
                        , Journal.liSubaccount = subaccount
                        , Journal.liSide = tlSide line
                        , Journal.liAmount = amount
                        , Journal.liCounterparty = Nothing
                        , Journal.liDueDate = tlDueDate line
                        , Journal.liMemo = tlMemo line
                        , Journal.liResource = Nothing
                        , Journal.liTags = tags {tagTax = tax}
                        }
            )
                <$> resolved accountOf
                <*> resolved (resolveAmount (tlAmount line))
                <*> resolveLineTags
                    state
                    ([TagRequest DepartmentAxisRequest d | Just d <- [present (tlDepartment line)]] <> tlTags line)
                <*> traverse (resolved . first (pure . lineTaxProblem) . taxOf (tlAmount line)) (tlTax line)
            where
                chart = bookChart state
                accountOf = do
                    account <- resolveAccount chart (tlAccount line)
                    (account,)
                        <$> traverse (resolveSubaccount chart account (tlAccount line)) (present (tlSubaccount line))
        resolveSettled target =
            (\account origination -> SettledLine account origination (ctLine target))
                <$> resolved (resolveAccount (bookChart state) (ctAccount target))
                <*> resolved (resolveLine (bookLedger state) (ctOrigination target))
                <*> resolved (resolveAmount (ctAmount target))
        settledLinesAllowed =
            resolved . first (map settledProblem) . toEither $
                validateSettledLines (rtPost request) (length (rtLines request)) (map ctLine (rtClearings request))
        taxOf = decideLineTax (bookLegalRules state) (rtDate request)
        settledProblem = \case
            SettlementRequiresPosting -> ClearingRequiresPosted
            SettledByUnknownLine line -> InvalidClearingLine line
