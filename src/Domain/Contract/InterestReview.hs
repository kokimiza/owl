-- | 記帳した利息の見越し・繰延べが、今の条件による額と合うかの点検（設計書 6.34.4、CHK-SCH-01）。
module Domain.Contract.InterestReview
    ( outdatedInterest
    )
where

import Data.Maybe (mapMaybe)
import Data.Time.Calendar (Day)

import Data.Map.Strict qualified as Map

import Domain.Contract
import Domain.Contract.Schedule (InterestPosition (..))
import Domain.Contract.SettlementService (interestThroughDay)
import Domain.Ledger.JournalEntry hiding (applyEvent)
import Domain.Shared.Money (Money (..))


{- | 渡した見越し・繰延べの仕訳のうち、今の条件で計算し直すと額が違うもの。

条件の変更は記帳の後にも記録できるので、記帳したときの額が合わなくなることがある。
差額修正した仕訳は、修正と合わせた額で比べる。計算できなくなったものも、合っているとは言えないので含める。
-}
outdatedInterest
    :: ContractContext -> LedgerState -> ContractState -> [(EntryId, ContractId, Day)] -> [EntryId]
outdatedInterest context ledger contracts accrued =
    [entry | (entry, contract, day) <- accrued, expected contract day /= Just (recordedAmount entry)]
    where
        expected contract day = do
            agreed <- contractTerms =<< findContract contract contracts
            position <- either (const Nothing) Just (interestThroughDay context agreed day)
            Just (maybe 0 (minor . positionAmount) position)
        -- 科目ごとの正味のうち、借方の合計。貸借が一致するので、見越し・繰延べの額になる
        recordedAmount entry =
            sum . filter (> 0) . Map.elems . Map.mapKeysWith (+) accountOf . netEffect $
                mapMaybe (`findEntry` ledger) (correctionGroup entry ledger)
        accountOf (account, _, _, _, _) = account
