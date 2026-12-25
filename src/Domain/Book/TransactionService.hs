{- | 取引の一括記録（要件 7.1・UX-018）。一つの取引を、事実 → 判断 → 仕訳 → 消込の一連のコマンドに組み立てる。

それぞれの記録の検証は各集約が行う。ここは、取引としてのまとまりの規則だけを持つ：事実の金額と取引先の決め方、
手入力の理由が要る場合、消込の前提。
-}
module Domain.Book.TransactionService
    ( TransactionInput (..)
    , TransactionIds (..)
    , SettledLine (..)
    , TransactionProblem (..)
    , isRecordReasonRequired
    , validateSettledLines
    , calculateFactAmount
    , recordTransactionCommands
    )
where

import Control.Applicative ((<|>))
import Data.Containers.ListUtils (nubOrd)
import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Data.Time.Calendar (Day)

import Data.List.NonEmpty qualified as NE

import Domain.Book.Account (AccountId, Side (..))
import Domain.Book.Command (BookCommand (..))
import Domain.Clearing (AllocationInput (..), ClearingCommand (..), ClearingId, ClearingInput (..))
import Domain.Ledger.JournalEntry (LineId (..))
import Domain.Policy (Treatment)
import Domain.Shared.Actor (Actor)
import Domain.Shared.Id (Id, Kind (KCounterparty, KEvidence, KLink))
import Domain.Shared.Money (Money (..), Positive, toMoney)
import Domain.Shared.Reason (Reason)
import Domain.Shared.Ref (EntityRef (..))
import Domain.Shared.Validation (Validation, check)

import Domain.Decision qualified as Decision
import Domain.Evidence qualified as Evidence
import Domain.Fact qualified as Fact
import Domain.Ledger.Journal qualified as Journal


-- | 参照を解決し終えた取引の内容。
data TransactionInput = TransactionInput {
    transactionKind :: Fact.FactKind
    , transactionDate :: Day
    , transactionDescription :: Text
    , transactionCounterparty :: Maybe (Id 'KCounterparty)
    -- ^ 取引全体の取引先。なければ先頭の明細の取引先を事実の取引先とする
    , transactionLines :: NonEmpty Journal.LineInput
    , transactionTreatment :: Treatment
    , transactionDecisionReason :: Maybe Reason
    , transactionRecordReason :: Reason
    , transactionEvidence :: [Id 'KEvidence]
    , transactionSettled :: [SettledLine]
    , transactionPosted :: Bool
    }
    deriving stock (Eq, Show)


-- | 今回の明細で消し込む既存の明細。明細の番号は 1 始まり。
data SettledLine = SettledLine {
    settledAccount :: AccountId
    , settledOrigination :: LineId
    , settledBy :: Int
    , settledAmount :: Positive
    }
    deriving stock (Eq, Show)


-- | 新しい記録の識別子。結び付けと消込は、必要な数だけ先頭から使う。
data TransactionIds = TransactionIds {
    newFact :: Fact.FactId
    , newDecision :: Decision.DecisionId
    , newEntry :: Journal.EntryId
    , newLinks :: [Id 'KLink]
    , newClearings :: [ClearingId]
    }


data TransactionProblem
    = -- | 消込は確定した明細どうしでだけできる
      SettlementRequiresPosting
    | -- | 今回の取引にない明細の番号
      SettledByUnknownLine Int
    deriving stock (Eq, Show)


-- | 手入力の理由は、証憑なしで確定する例外のときだけ必須とする。
isRecordReasonRequired :: Bool -> Bool -> Bool
isRecordReasonRequired posted hasEvidence = posted && not hasEvidence


-- | 消込の前提：確定する取引で、今回の明細（1 から @count@）を使うこと。
validateSettledLines :: Bool -> Int -> [Int] -> Validation [TransactionProblem] ()
validateSettledLines posted count wanted =
    check (posted || null wanted) SettlementRequiresPosting
        <* traverse (\line -> check (1 <= line && line <= count) (SettledByUnknownLine line)) wanted


-- | 事実の金額。借方と貸方の合計の大きい方とする（下書きでは片側だけのことも、一致しないこともある）。
calculateFactAmount :: NonEmpty Journal.LineInput -> Money
calculateFactAmount inputs@(line :| _) =
    Money (currency (toMoney (Journal.liAmount line))) (max (total Debit) (total Credit))
    where
        total side = sum [minor (toMoney (Journal.liAmount l)) | l <- toList inputs, Journal.liSide l == side]


recordTransactionCommands
    :: TransactionIds -> Fact.KnowledgeInput -> Actor -> Day -> TransactionInput -> NonEmpty BookCommand
recordTransactionCommands ids known actor decidedOn input =
    WriteFact
        (Fact.RecordFact known fact Fact.AsConfirmed (Fact.Manual (transactionRecordReason input)) content)
        :| WriteDecision (Decision.RecordDecision (newDecision ids) decision (Just target))
        : zipWith
            (\link evidence -> WriteEvidence (Evidence.LinkEvidence link (RefFact fact) evidence))
            (newLinks ids)
            (transactionEvidence input)
            <> settle ids input
    where
        fact = newFact ids
        content =
            Fact.FactContent {
                Fact.kind = transactionKind input
                , Fact.dates = Fact.FactDates (transactionDate input) Nothing Nothing Nothing Nothing
                , Fact.description = transactionDescription input
                , Fact.counterparty =
                    transactionCounterparty input <|> Journal.liCounterparty (NE.head (transactionLines input))
                , Fact.amount = calculateFactAmount (transactionLines input)
                , Fact.items = []
                , Fact.contract = Nothing
                }
        decision =
            Decision.DecisionInput {
                Decision.inputSubjects = RefFact fact :| []
                , Decision.inputKind = Decision.Recognition
                , Decision.inputTreatment = transactionTreatment input
                , Decision.inputOutcome = Decision.Postings (transactionLines input) Nothing
                , Decision.inputReason = transactionDecisionReason input
                , Decision.inputBasisFacts = []
                , Decision.inputEstimates = []
                , Decision.inputCalculation = Nothing
                , Decision.inputActor = actor
                , Decision.inputDecidedOn = decidedOn
                , Decision.inputEffectiveOn = transactionDate input
                , Decision.inputManual = False
                , Decision.inputChange = Nothing
                , Decision.inputPeriodEffects = []
                , Decision.inputImpracticable = Nothing
                }
        target =
            Decision.JournalTarget {
                Decision.targetEntry = newEntry ids
                , Decision.targetKind = Journal.Regular
                , Decision.targetDescription = transactionDescription input
                , Decision.targetPost = transactionPosted input
                , Decision.targetPostingKey = Nothing
                , Decision.targetReversals = []
                , Decision.targetReversalPlan = Nothing
                }


-- | 消込は勘定科目ごとに一つにまとめる。
settle :: TransactionIds -> TransactionInput -> [BookCommand]
settle ids input =
    [ WriteClearing
        ( RecordClearing
            clearing
            ClearingInput {
                ciAccount = account
                , ciAppliedOn = transactionDate input
                , ciAllocations =
                    [ AllocationInput (settledOrigination s) (LineId (newEntry ids) (settledBy s)) (settledAmount s)
                    | s <- settled
                    , settledAccount s == account
                    ]
                , ciMemo = Nothing
                }
        )
    | (clearing, account) <- zip (newClearings ids) (nubOrd (map settledAccount settled))
    ]
    where
        settled = transactionSettled input
