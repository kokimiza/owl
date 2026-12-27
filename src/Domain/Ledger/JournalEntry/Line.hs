{-# LANGUAGE OrPatterns #-}
{-# LANGUAGE PatternSynonyms #-}

-- | 仕訳の明細・由来・転記キー（値オブジェクトと集約の子。設計書 6.6）。
module Domain.Ledger.JournalEntry.Line
    ( EntryId
    , EntryKind (..)
    , EntryStatus (..)
    , PostingKey (..)
    , decisionPostingKey
    , Origin (..)
    , enteredOrigin
    , originDecisions
    , originEntry
    , ReversalPlan (..)
    , LineInput (..)
    , DraftInput (..)
    , JournalLine (..)
    , data LineView
    , lineAccount
    , lineAmount
    , lineCounterparty
    , lineDueDate
    , lineMemo
    , lineNo
    , lineResource
    , lineSide
    , lineSubaccount
    , lineTags
    , lineInputOf
    , toLine
    , amountOn
    , inputTotal
    , signedAmount
    )
where

import Data.Data (Data)
import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty)
import Data.Text (Text)
import Data.Time.Calendar (Day)
import GHC.Generics (Generic)

import Data.UUID.Types qualified as UUID

import Domain.Book.Account (AccountId, Side (..), SubaccountId)
import Domain.Contract.Schedule (ScheduleItem)
import Domain.Management.Tags (AllocationId, LineTags, Occurrence, PeriodKey)
import Domain.Master.Counterparty (CounterpartyId)
import Domain.Shared.Id
import Domain.Shared.Money
import Domain.Shared.Reason


type EntryId = Id 'KJournal


data EntryKind = Regular | Opening | ClosingAdjustment | Reversal
    deriving stock (Data, Eq, Generic, Show)


data EntryStatus = Draft | Posted
    deriving stock (Data, Eq, Generic, Show)


newtype PostingKey = PostingKey Text
    deriving stock (Data, Eq, Generic, Ord, Show)


-- | 何の・いつの分かを決めない判断から作る仕訳の転記キー。判断ごとに違う。
decisionPostingKey :: Id 'KDecision -> PostingKey
decisionPostingKey (Id uuid) = PostingKey ("dec:" <> UUID.toText uuid <> ":1")


data Origin
    = FromDecisions (NonEmpty (Id 'KDecision))
    | Manual Reason
    | ReversalOf EntryId Reason
    | -- | 訂正：グループ全体を取り消して正しい仕訳を記録する（K2）。対象はグループの根
      CorrectionOf EntryId Reason (NonEmpty (Id 'KDecision))
    | -- | 差額修正：元の仕訳を残し差額だけを記録する（K5）。対象はグループの根
      AdjustmentOf EntryId (NonEmpty (Id 'KDecision))
    | -- | 期首残高（J11）。根拠（前期の決算書など）を理由に残す
      OpeningBalance Reason
    | -- | 定期取引の発生回から作った下書き（6.24.3、MG9）。確定は利用者の操作による
      FromRecurrence Occurrence
    | -- | 期首の取崩し（6.24.4、MG12）。誤りを正す取消（'ReversalOf'）とは別の由来
      ScheduledReversalOf EntryId
    | -- | 費用配賦から作った下書き（6.24.6、MG15）。確定は利用者の操作による
      FromAllocation AllocationId PeriodKey
    | -- | 返済の予定の回や、利息の見越しから作った下書き（6.34.3、PS5）。確定は利用者の操作による
      FromSchedule (Id 'KContract) ScheduleItem
    deriving stock (Data, Eq, Generic, Show)


-- | 由来が根拠に挙げる会計判断。通常の転記だけでなく、訂正と差額修正の判断も含む。
originDecisions :: Origin -> [Id 'KDecision]
originDecisions = \case
    FromDecisions decisions -> toList decisions
    CorrectionOf _ _ decisions -> toList decisions
    AdjustmentOf _ decisions -> toList decisions
    Manual _ -> []
    ReversalOf _ _ -> []
    OpeningBalance _ -> []
    FromRecurrence _ -> []
    ScheduledReversalOf _ -> []
    FromAllocation _ _ -> []
    FromSchedule _ _ -> []


-- | 由来が指す元の仕訳（取消・訂正・差額修正・期首の取崩しの対象）。
originEntry :: Origin -> Maybe EntryId
originEntry = \case
    ReversalOf entry _ -> Just entry
    CorrectionOf entry _ _ -> Just entry
    AdjustmentOf entry _ -> Just entry
    ScheduledReversalOf entry -> Just entry
    FromDecisions _ -> Nothing
    Manual _ -> Nothing
    OpeningBalance _ -> Nothing
    FromRecurrence _ -> Nothing
    FromAllocation _ _ -> Nothing
    FromSchedule _ _ -> Nothing


-- | 利用者が入力した仕訳の由来。期首残高は手入力とは別の由来を持つ（J11、設計書 6.8.7）。
enteredOrigin :: EntryKind -> Reason -> Origin
enteredOrigin = \case
    Opening -> OpeningBalance
    _ -> Manual


-- | 逆仕訳の予定（6.24.4）。見越・繰延を 'reverseOn' に取り崩す計画で、仕訳と一緒に記録する。
newtype ReversalPlan = ReversalPlan {reverseOn :: Day}
    deriving stock (Data, Eq, Generic, Ord, Show)


data LineInput = LineInput {
    liAccount :: AccountId
    , liSubaccount :: Maybe SubaccountId
    , liSide :: Side
    , liAmount :: Positive
    , liCounterparty :: Maybe CounterpartyId
    , liDueDate :: Maybe Day
    , liMemo :: Maybe Text
    , liResource :: Maybe (Id 'KResource)
    , liTags :: LineTags
    }
    deriving stock (Data, Eq, Generic, Show)


-- | 入力した明細の片側の合計。
inputTotal :: Foldable f => Side -> f LineInput -> Integer
inputTotal side =
    foldl'
        (\total line -> if liSide line == side then total + minor (toMoney (liAmount line)) else total)
        0


data DraftInput = DraftInput {
    diKind :: EntryKind
    , diDate :: Day
    , diDescription :: Text
    , diLines :: [LineInput]
    , diOrigin :: Origin
    , diPostingKey :: Maybe PostingKey
    , diReversal :: Maybe ReversalPlan
    }
    deriving stock (Data, Eq, Generic, Show)


-- 子エンティティ ------------------------------------------------------------

data JournalLine = JournalLine {
    jlNo :: Int
    , jlAccount :: AccountId
    , jlSubaccount :: Maybe SubaccountId
    , jlSide :: Side
    , jlAmount :: Positive
    , jlCounterparty :: Maybe CounterpartyId
    , jlDueDate :: Maybe Day
    , jlMemo :: Maybe Text
    , jlResource :: Maybe (Id 'KResource)
    , jlTags :: LineTags
    }
    deriving stock (Data, Eq, Generic, Show)


-- | 公開するアクセサは読み取り専用。明細の編集は仕訳の下書きを経由する。
pattern LineView
    :: Int
    -> AccountId
    -> Maybe SubaccountId
    -> Side
    -> Positive
    -> Maybe CounterpartyId
    -> Maybe Day
    -> Maybe Text
    -> Maybe (Id 'KResource)
    -> LineTags
    -> JournalLine
pattern LineView {
    lineNo
    , lineAccount
    , lineSubaccount
    , lineSide
    , lineAmount
    , lineCounterparty
    , lineDueDate
    , lineMemo
    , lineResource
    , lineTags
    } <-
    JournalLine {
        jlNo = lineNo
        , jlAccount = lineAccount
        , jlSubaccount = lineSubaccount
        , jlSide = lineSide
        , jlAmount = lineAmount
        , jlCounterparty = lineCounterparty
        , jlDueDate = lineDueDate
        , jlMemo = lineMemo
        , jlResource = lineResource
        , jlTags = lineTags
        }


{-# COMPLETE LineView #-}


toLine :: Int -> LineInput -> JournalLine
toLine n li =
    JournalLine
        n
        (liAccount li)
        (liSubaccount li)
        (liSide li)
        (liAmount li)
        (liCounterparty li)
        (liDueDate li)
        (liMemo li)
        (liResource li)
        (liTags li)


-- | その側を正とした、符号付きの金額。
amountOn :: Side -> JournalLine -> Integer
amountOn side l = if lineSide l == side then amount else negate amount
    where
        amount = minor (toMoney (lineAmount l))


-- | 借方を正とした、符号付きの金額。
signedAmount :: JournalLine -> Integer
signedAmount = amountOn Debit


-- | 明細を作った入力。
lineInputOf :: JournalLine -> LineInput
lineInputOf l =
    LineInput {
        liAccount = lineAccount l
        , liSubaccount = lineSubaccount l
        , liSide = lineSide l
        , liAmount = lineAmount l
        , liCounterparty = lineCounterparty l
        , liDueDate = lineDueDate l
        , liMemo = lineMemo l
        , liResource = lineResource l
        , liTags = lineTags l
        }
