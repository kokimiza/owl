-- | 科目・期間・割当ごとの実績と、割当の名前（設計書 6.24.5）。
module Query.BudgetVarianceView.Actual
    ( dimensionLabels
    , normalSideAmount
    , actualByCell
    )
where

import Data.Map.Strict (Map)
import Data.Text (Text)

import Data.Map.Strict qualified as Map

import Domain.Book (BookState, bookChart, bookLedger, bookManagement)
import Domain.Book.Account (Side (..), deriveNormalSide, findAccount)
import Domain.Ledger.Journal (amountOn)
import Domain.Ledger.JournalEntry
    ( JournalLine
    , accountingDate
    , findDraftEntries
    , findPostedEntries
    , journalLines
    , lineAccount
    )
import Domain.Management
    ( BudgetCellKey (..)
    , dimensionName
    , dimensionValues
    , effectiveTags
    , findDimension
    , valueName
    )
import Domain.Management.Tags (LineTags (..), periodKeyOfDay, withoutTax)


dimensionLabels :: BookState -> LineTags -> [(Text, Text)]
dimensionLabels state tags =
    [ (dimensionName dimension, valueName value)
    | (dimensionId, valueId) <- Map.toList (tagCustom tags)
    , Just dimension <- [findDimension dimensionId (bookManagement state)]
    , Just value <- [Map.lookup valueId (dimensionValues dimension)]
    ]


{- | 明細の金額を通常残高側を正として読む。
科目が分からなければ借方を正とする。
-}
normalSideAmount :: BookState -> JournalLine -> Integer
normalSideAmount state line =
    amountOn (maybe Debit deriveNormalSide (findAccount (lineAccount line) (bookChart state))) line


actualByCell :: BookState -> Bool -> Map BudgetCellKey Integer
actualByCell state includeDrafts =
    Map.fromListWith
        (+)
        [ ( BudgetCellKey
                (lineAccount line)
                (periodKeyOfDay (accountingDate entry))
                (withoutTax (effectiveTags (bookManagement state) entry line))
          , normalSideAmount state line
          )
        | entry <-
            findPostedEntries (bookLedger state)
                <> if includeDrafts then findDraftEntries (bookLedger state) else []
        , line <- journalLines entry
        ]
