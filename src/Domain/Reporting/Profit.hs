{- | 利益の計算（設計書 6.12）。

利益は純資産の科目に記録されないので、収益・費用の科目の明細から導く。
-}
module Domain.Reporting.Profit
    ( deriveProfit
    )
where

import Domain.Book.Account (ChartState, Side (..), accountType, findAccount, isProfitAndLoss)
import Domain.Ledger.Journal (JournalEntry, amountOn, journalLines, lineAccount)


-- | 仕訳の利益：収益・費用の科目の、貸方−借方。損失なら負になる。
deriveProfit :: ChartState -> [JournalEntry] -> Integer
deriveProfit chart entries =
    sum
        [ amountOn Credit line
        | entry <- entries
        , line <- journalLines entry
        , Just account <- [findAccount (lineAccount line) chart]
        , isProfitAndLoss (accountType account)
        ]
