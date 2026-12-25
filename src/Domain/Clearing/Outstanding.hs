{- | ある会計日の時点の、未消込管理の明細とその残り（設計書 6.9.1、FR-OPN-001、FR-HIS-012）。

その日までに会計上の効果を持っていた仕訳の明細だけを対象にし、消込は、その日までに適用した有効なものだけを数える。
後日の取消・消込は、その日の時点ではまだ起きていないものとして扱う。
-}
module Domain.Clearing.Outstanding
    ( Outstanding (..)
    , outstandingRemaining
    , isSettled
    , outstandingLine
    , outstandingOn
    , settlementsByLine
    )
where

import Data.Map.Strict (Map)
import Data.Time.Calendar (Day)

import Data.Map.Strict qualified as Map

import Domain.Book.Account (Account, ChartState, deriveNormalSide, findAccount, openItem)
import Domain.Clearing.Clearing
import Domain.Ledger.JournalEntry
    ( JournalEntry
    , JournalLine
    , LedgerState
    , entryId
    , findEntriesActiveOn
    , journalLines
    , lineAccount
    , lineAmount
    , lineNo
    , lineSide
    )
import Domain.Shared.Id (LineId (..))
import Domain.Shared.Money (minor, toMoney)


data Outstanding = Outstanding {
    outstandingEntry :: JournalEntry
    , outstandingJournalLine :: JournalLine
    , outstandingAccount :: Account
    , outstandingKind :: OpenItemKind
    , outstandingSettled :: Integer
    -- ^ 消し込んだ金額
    , outstandingLastSettledOn :: Maybe Day
    -- ^ 最後に消し込んだ日。消込がなければ 'Nothing'
    }
    deriving stock (Eq, Show)


outstandingLine :: Outstanding -> LineId
outstandingLine o = LineId (entryId (outstandingEntry o)) (lineNo (outstandingJournalLine o))


-- | まだ消し込んでいない金額。
outstandingRemaining :: Outstanding -> Integer
outstandingRemaining o = minor (toMoney (lineAmount (outstandingJournalLine o))) - outstandingSettled o


isSettled :: Outstanding -> Bool
isSettled = (<= 0) . outstandingRemaining


-- | @day@ の時点の、未消込管理の明細のすべて（消し込み終えたものを含む）。
outstandingOn :: ChartState -> LedgerState -> ClearingState -> Day -> [Outstanding]
outstandingOn chart ledger clearings day =
    [ Outstanding {
        outstandingEntry = entry
        , outstandingJournalLine = line
        , outstandingAccount = account
        , outstandingKind = if lineSide line == deriveNormalSide account then Origination else Resolution
        , outstandingSettled = maybe 0 fst settled
        , outstandingLastSettledOn = snd <$> settled
        }
    | entry <- findEntriesActiveOn day ledger
    , line <- journalLines entry
    , Just account <- [findAccount (lineAccount line) chart]
    , openItem account
    , let
        settled = Map.lookup (LineId (entryId entry) (lineNo line)) settlements
    ]
    where
        settlements = settledOn day clearings


-- | 明細ごとの、@day@ までに適用した有効な消込の金額の合計と、最後の適用日。
settledOn :: Day -> ClearingState -> Map LineId (Integer, Day)
settledOn day clearings =
    Map.fromListWith
        (\(amountA, dayA) (amountB, dayB) -> (amountA + amountB, max dayA dayB))
        [ (line, (minor (toMoney (allocatedAmount allocation)), appliedOn clearing))
        | clearing <- findAllClearings clearings
        , not (isCancelled clearing)
        , appliedOn clearing <= day
        , allocation <- allocationList clearing
        , line <- [origination allocation, resolution allocation]
        ]


-- | 明細ごとの、有効な消込の適用日と金額。
settlementsByLine :: ClearingState -> Map LineId [(Day, Integer)]
settlementsByLine clearings =
    Map.fromListWith
        (<>)
        [ (line, [(appliedOn clearing, minor (toMoney (allocatedAmount allocation)))])
        | clearing <- findAllClearings clearings
        , not (isCancelled clearing)
        , allocation <- allocationList clearing
        , line <- [origination allocation, resolution allocation]
        ]
