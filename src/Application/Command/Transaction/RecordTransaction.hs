{- | 取引情報と仕訳明細表の一括記録（要件 7.1, UX-018）。

経済的事実・会計判断・仕訳は別々の記録として作られ、事実 → 判断 → 仕訳の由来が残る。
証憑は事実へ結び、消込対象は同じ Tx の後段で消込として記録する。
判断と仕訳と消込の検証はすべてドメインが行う。
-}
module Application.Command.Transaction.RecordTransaction
    ( recordTransaction
    )
where

import Control.Applicative ((<|>))
import Data.Containers.ListUtils (nubOrd)
import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (catMaybes)
import Data.Text (Text)
import Data.Time.Clock (UTCTime (..))

import Data.List.NonEmpty qualified as NE
import Data.Map.Strict qualified as Map
import Data.Text qualified as T

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Application.Port.Resolve.Error (RequestError (..), Resolving, resolved)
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
    , bookManagement
    )
import Domain.Book.Account (AccountId, Side (..), SubaccountId)
import Domain.Clearing (AllocationInput (..), ClearingCommand (..), ClearingInput (..))
import Domain.Ledger.JournalEntry (LineId (..))
import Domain.Management.Tags
    ( DepartmentId
    , LineTags (..)
    , LineTax (..)
    , calculateTaxAmount
    , emptyLineTags
    )
import Domain.Shared.Money (Positive, toMoney)
import Domain.Shared.Reason (Reason)
import Domain.Shared.Ref (EntityRef (..))
import Domain.Shared.Validation (failure, ok)

import Domain.Decision qualified as Decision
import Domain.Evidence qualified as Evidence
import Domain.Fact qualified as Fact
import Domain.Ledger.Journal qualified as Journal
import Domain.Master.Counterparty qualified as Counterparty


-- | 詰め替え済みの明細。取引先は書かれたまま（ID か名称）持ち、登録後に識別子へ替える。
data ResolvedLine = ResolvedLine {
    rlAccount :: AccountId
    , rlSubaccount :: Maybe SubaccountId
    , rlSide :: Side
    , rlAmount :: Positive
    , rlCounterparty :: Maybe Text
    , rlDepartment :: Maybe DepartmentId
    , rlTax :: Maybe LineTax
    , rlRequest :: TransactionLineRequest
    }


data ResolvedClearing = ResolvedClearing {
    rcAccount :: AccountId
    , rcOrigination :: LineId
    , rcLine :: Int
    , rcAmount :: Positive
    }


recordTransaction
    :: CommandEnv
    -> BookState
    -> RecordTransactionRequest
    -> Either AppError (Committed RecordTransactionResponse)
recordTransaction env state request = do
    (lines', factAmount, recordReason, decisionReason, evidence, known, clearings) <-
        requested
            ( (,,,,,,)
                <$> traverse resolveTxLine (toList (rtLines request))
                <*> factAmountOf
                <*> recordReasonOf
                <*> traverse (resolved . resolveReason "reason") (present (rtReason request))
                <*> traverse (resolved . resolveEvidence (bookEvidence state)) (rtEvidence request)
                <*> traverse knownParty partyNames
                <*> traverse resolveClearingTarget (rtClearings request)
            )
    let
        fact = freshId 1 env
        decision = freshId 2 env
        entry = freshId 3 env
        links = [freshId (3 + i) env | i <- [1 .. length evidence]]
        -- 名称に一致する取引先がなければ、同じ Tx で登録して参照する（設計書 6.23.2）
        unknownNames = [name | (name, Nothing) <- known]
        partyBase = 4 + length evidence
        newParties = zip unknownNames [freshId (partyBase + i) env | i <- [0 ..]]
        partyOf =
            Map.fromList ([(name, existing) | (name, Just existing) <- known] <> newParties)
        registration =
            [ WriteCounterparty
                ( Counterparty.RegisterCounterparty
                    newId
                    (Counterparty.CounterpartyInput name Nothing Nothing Nothing Nothing (Counterparty.Other :| []))
                )
            | (name, newId) <- newParties
            ]
        partyFor name = name >>= flip Map.lookup partyOf
        headerParty = partyFor (rtCounterparty request) <|> firstParty
            where
                firstParty = case [partyFor (rlCounterparty line) | line <- lines'] of
                    party : _ -> party
                    [] -> Nothing
        lineInput line =
            Journal.LineInput {
                Journal.liAccount = rlAccount line
                , Journal.liSubaccount = rlSubaccount line
                , Journal.liSide = rlSide line
                , Journal.liAmount = rlAmount line
                , Journal.liCounterparty = partyFor (rlCounterparty line)
                , Journal.liDueDate = tlDueDate (rlRequest line)
                , Journal.liMemo = tlMemo (rlRequest line)
                , Journal.liResource = Nothing
                , Journal.liTags =
                    emptyLineTags {
                        tagDepartment = rlDepartment line
                        , tagTax = rlTax line
                        }
                }
        content =
            Fact.FactContent {
                Fact.kind = rtKind request
                , Fact.dates = Fact.FactDates (rtDate request) Nothing Nothing Nothing Nothing
                , Fact.description = rtDescription request
                , Fact.counterparty = headerParty
                , Fact.amount = toMoney factAmount
                , Fact.items = []
                , Fact.contract = Nothing
                }
        decisionInput =
            Decision.DecisionInput {
                Decision.inputSubjects = RefFact fact :| []
                , Decision.inputKind = Decision.Recognition
                , Decision.inputTreatment = rtTreatment request
                , Decision.inputOutcome =
                    Decision.Postings (NE.fromList (map lineInput lines')) Nothing
                , Decision.inputReason = decisionReason
                , Decision.inputBasisFacts = []
                , Decision.inputEstimates = []
                , Decision.inputCalculation = Nothing
                , Decision.inputActor = recordedBy env
                , Decision.inputDecidedOn = utctDay (envRecordedAt env)
                , Decision.inputEffectiveOn = rtDate request
                , Decision.inputManual = False
                , Decision.inputChange = Nothing
                , Decision.inputPeriodEffects = []
                , Decision.inputImpracticable = Nothing
                }
        target =
            Decision.JournalTarget {
                Decision.targetEntry = entry
                , Decision.targetKind = Journal.Regular
                , Decision.targetDescription = rtDescription request
                , Decision.targetPost = rtPost request
                , Decision.targetPostingKey = Nothing
                , Decision.targetReversals = []
                , Decision.targetReversalPlan = Nothing
                }
        clearingBase = partyBase + length unknownNames
        clearingCommands =
            [ WriteClearing
                ( RecordClearing
                    (freshId (clearingBase + i) env)
                    ClearingInput {
                        ciAccount = account
                        , ciAppliedOn = rtDate request
                        , ciAllocations =
                            [ AllocationInput (rcOrigination c) (LineId entry (rcLine c)) (rcAmount c)
                            | c <- clearings
                            , rcAccount c == account
                            ]
                        , ciMemo = Nothing
                        }
                )
            | (i, account) <- zip [0 ..] (nubOrd (map rcAccount clearings))
            ]
    committed <-
        commitCommands env state . NE.prependList registration $
            WriteFact
                (Fact.RecordFact (factKnowledge env Nothing) fact Fact.AsConfirmed (Fact.Manual recordReason) content)
                :| ( WriteDecision (Decision.RecordDecision decision decisionInput (Just target))
                        : [WriteEvidence (Evidence.LinkEvidence l (RefFact fact) e) | (l, e) <- zip links evidence]
                            <> clearingCommands
                   )
    pure $
        respond committed $ \after ->
            RecordTransactionResponse
                (displayFactIn (bookFacts after) fact)
                (displayDecisionIn (bookDecisions after) decision)
                (displayEntryIn (bookLedger after) entry)
                (rtPost request)
    where
        present = (>>= \value -> if T.null (T.strip value) then Nothing else Just (T.strip value))
        effectiveName line = present (tlCounterparty line) <|> present (rtCounterparty request)
        partyNames =
            nubOrd (catMaybes (present (rtCounterparty request) : map effectiveName (toList (rtLines request))))
        knownParty name = (name,) <$> resolved (findCounterpartyByIdOrName (bookCounterparties state) name)
        -- 事実の金額は借方合計。借方がなければ貸方合計を使う
        factAmountOf =
            let
                total side = sum [tlAmount line | line <- toList (rtLines request), tlSide line == side]
                amount = max (total Debit) (total Credit)
            in
                resolved (resolveAmount (if amount > 0 then amount else 1))
        -- 手入力理由は、証憑なしで確定する例外時だけ必須。通常は既定の理由を残す
        recordReasonOf :: Resolving Reason
        recordReasonOf = case present (rtRecordReason request) of
            Just reason -> resolved (resolveReason "recordReason" reason)
            Nothing
                | rtPost request && null (rtEvidence request) -> failure [EmptyReason "recordReason"]
                | otherwise -> resolved (resolveReason "recordReason" "取引入力画面から記録")
        resolveTxLine line =
            ( \(account, subaccount) amount department tax ->
                ResolvedLine account subaccount (tlSide line) amount (effectiveName line) department tax line
            )
                <$> resolved accountOf
                <*> resolved (resolveAmount (tlAmount line))
                <*> traverse (resolved . resolveDepartment (bookManagement state)) (present (tlDepartment line))
                <*> traverse taxOf (tlTax line)
            where
                chart = bookChart state
                accountOf = do
                    account <- resolveAccount chart (tlAccount line)
                    (account,)
                        <$> traverse (resolveSubaccount chart account (tlAccount line)) (present (tlSubaccount line))
                taxOf tax = case lineTaxAmount tax of
                    Just amount
                        | amount < 0 -> failure [InvalidTaxAmount amount]
                        | otherwise -> ok tax
                    Nothing -> ok tax {lineTaxAmount = Just (calculateTaxAmount tax (tlAmount line))}
        resolveClearingTarget target =
            (\account origination amount _ _ -> ResolvedClearing account origination (ctLine target) amount)
                <$> resolved (resolveAccount (bookChart state) (ctAccount target))
                <*> resolved (resolveLine (bookLedger state) (ctOrigination target))
                <*> resolved (resolveAmount (ctAmount target))
                <*> lineCheck
                <*> postedCheck
            where
                lineCheck
                    | 1 <= ctLine target && ctLine target <= length (rtLines request) = ok ()
                    | otherwise = failure [InvalidClearingLine (ctLine target)]
                postedCheck
                    | rtPost request = ok ()
                    | otherwise = failure [ClearingRequiresPosted]
