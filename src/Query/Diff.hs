{- | 意味的差分（@owl diff@、設計書 6.14.4、FR-DIF-*）。

比較元 A と比較先 B（6.14.1 の参照。B の既定は現在の状態）について、B の祖先集合にあって A にない Tx の変更内容
（種類・理由。'Query.Log' の項目）、A にあって B にない Tx（記録の欠落または別の系列。会計上の取消ではない）、
同じ会計日までの科目別・会計要素別の残高の前後を示す。各項目は識別子を持ち、@show@・@trace@・@graph@ で辿れる。
-}
module Query.Diff
    ( SemanticDiff (..)
    , BalanceChange (..)
    , ElementChange (..)
    , DiffError (..)
    , semanticDiff
    , compareBooks
    )
where

import Control.Applicative ((<|>))
import Data.Bifunctor (first)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Time.Calendar (Day, fromGregorian)
import Data.Time.Clock (UTCTime (..))

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Domain.Book
import Domain.Book.Account (AccountType (..))
import Domain.Event (DomainEvent)
import Domain.Shared.Id (Id, Kind (KTx))
import Query.FinancialView (AccountBalanceRow (..), trialBalance)
import Query.History (HistoryError, RecordedAt (..), asRecordedAt)
import Query.Log (LogEntry (..), LogError, transactionLog)


-- | 科目の残高（通常残高側を正）の前後。
data BalanceChange = BalanceChange {
    changeCode :: Text
    , changeName :: Text
    , changeType :: AccountType
    , changeBefore :: Integer
    , changeAfter :: Integer
    }
    deriving stock (Eq, Show)


-- | 会計要素（資産・負債・純資産・収益・費用）の合計の前後。
data ElementChange = ElementChange AccountType Integer Integer
    deriving stock (Eq, Show)


-- | A と B の意味的な差分。'diffAdded' は B にあって A にない Tx（位相順）。
data SemanticDiff = SemanticDiff {
    diffAdded :: [LogEntry]
    , diffMissing :: [Id 'KTx]
    -- ^ A にあって B にない Tx（記録の欠落、または別の系列）
    , diffBalances :: [BalanceChange]
    -- ^ 残高の変わった科目
    , diffElements :: [ElementChange]
    -- ^ 合計の変わった会計要素
    , diffProfit :: Maybe (Integer, Integer)
    -- ^ 損益（収益 − 費用）の前後。変わったときだけ（FR-DIF-007）
    }
    deriving stock (Eq, Show)


data DiffError
    = DiffHistory HistoryError
    | DiffLog LogError
    deriving stock (Eq, Show)


-- | 会計日 @asOf@ までの集計で、A（@from@）と B（@to@、'Nothing' なら現在）を比べる。
semanticDiff
    :: Day
    -> [(TxHeader, [DomainEvent])]
    -> RecordedAt
    -> Maybe RecordedAt
    -> Either DiffError SemanticDiff
semanticDiff asOf history from to = do
    before <- first DiffHistory (asRecordedAt from history)
    after <- first DiffHistory (asRecordedAt (fromMaybe everything to) history)
    entries <- first DiffLog (transactionLog Map.empty Nothing history)
    pure (compareBooks asOf entries before after)
    where
        -- 現在：記録したすべての Tx
        everything = AtTime (maximum (minimalTime : map (txRecordedAt . fst) history))
        minimalTime = UTCTime (fromGregorian 1 1 1) 0


{- | 会計日 @asOf@ までの集計で、帳簿の状態 A（@before@）と B（@after@）を比べる。@entries@ は両方の Tx を含む変更履歴
（位相順）。
-}
compareBooks :: Day -> [LogEntry] -> BookState -> BookState -> SemanticDiff
compareBooks asOf entries before after =
    let
        txsOf = Set.fromList . bookTransactionIds
        (inA, inB) = (txsOf before, txsOf after)
        totalsOf state = Map.fromList [(balanceCode r, r) | r <- trialBalance asOf state]
        (rowsA, rowsB) = (totalsOf before, totalsOf after)
        amount = maybe 0 balanceAmount
        elementsOf rows = Map.fromListWith (+) [(balanceType r, balanceAmount r) | r <- Map.elems rows]
        (elementsA, elementsB) = (elementsOf rowsA, elementsOf rowsB)
    in
        SemanticDiff {
            diffAdded = [e | e <- entries, logTx e `Set.member` inB, not (logTx e `Set.member` inA)]
            , diffMissing = [logTx e | e <- entries, logTx e `Set.member` inA, not (logTx e `Set.member` inB)]
            , diffBalances =
                [ BalanceChange code (balanceName r) (balanceType r) (amount a) (amount b)
                | code <- Set.toList (Map.keysSet rowsA <> Map.keysSet rowsB)
                , let
                    a = Map.lookup code rowsA
                    b = Map.lookup code rowsB
                , Just r <- [b <|> a]
                , amount a /= amount b
                ]
            , diffElements =
                [ ElementChange
                    element
                    (Map.findWithDefault 0 element elementsA)
                    (Map.findWithDefault 0 element elementsB)
                | element <- [minBound .. maxBound]
                , Map.findWithDefault 0 element elementsA /= Map.findWithDefault 0 element elementsB
                ]
            , diffProfit =
                let
                    profitOf elements = Map.findWithDefault 0 Income elements - Map.findWithDefault 0 Expense elements
                    (a, b) = (profitOf elementsA, profitOf elementsB)
                in
                    if a == b then Nothing else Just (a, b)
            }
