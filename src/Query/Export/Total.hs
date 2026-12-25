-- | 科目ごとの借方・貸方の合計
module Query.Export.Total
    ( totalsByAccount
    )
where

import Data.List (sortOn)

import Data.Map.Strict qualified as Map

import Domain.Book (BookState, bookChart)
import Domain.Book.Account (Account, Side (..), code, findAccount)
import Domain.Ledger.Journal
    ( EntryId
    , JournalEntry
    , entryId
    , journalLines
    , lineAccount
    , lineAmount
    , lineSide
    )
import Domain.Shared.Money (Money (..), minor, toMoney)


totalsByAccount
    :: BookState -> [JournalEntry] -> [(Account, (Integer, Integer, Int), [EntryId])]
totalsByAccount state entries =
    sortOn
        (\(account, _, _) -> code account)
        [ (account, totals, entryIds)
        | (accountId', (totals, entryIds)) <- Map.toList grouped
        , Just account <- [findAccount accountId' (bookChart state)]
        ]
    where
        grouped =
            Map.fromListWith
                merge
                [ ( lineAccount line
                  ,
                      (
                          ( if lineSide line == Debit then amount else 0
                          , if lineSide line == Credit then amount else 0
                          , 1
                          )
                      , [entryId entry]
                      )
                  )
                | entry <- entries
                , line <- journalLines entry
                , let
                    amount = minor (toMoney (lineAmount line))
                ]
        merge ((d1, c1, n1), ids1) ((d2, c2, n2), ids2) =
            ((d1 + d2, c1 + c2, n1 + n2), ids1 <> ids2)
