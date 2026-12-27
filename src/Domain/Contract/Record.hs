-- | 契約（集約の子）。期日・解約の通知の期限・予定表を自分の状態から導く。
module Domain.Contract.Record
    ( Contract (..)
    , contractEvidence
    , contractSettlements
    , nextApportionmentNumber
    , isActiveOn
    , noticeDeadline
    , paymentDaysBetween
    , contractSchedule
    )
where

import Data.Data (Data)
import Data.Map.Strict (Map)
import Data.Set (Set)
import Data.Time.Calendar (Day, addDays, addGregorianMonthsClip)
import GHC.Generics (Generic)

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Domain.Contract.Agreement
import Domain.Contract.Apportionment
import Domain.Contract.Content
import Domain.Contract.Schedule
import Domain.Contract.Settlement
import Domain.Evidence (EvidenceId)
import Domain.Shared.Id


data Contract = Contract {
    contractId :: !ContractId
    , contractContent :: !ContractInput
    , linkedEvidence :: !(Set EvidenceId)
    -- ^ 契約書などの証憑。証憑の原本は証憑の集約が持つ。
    , terminatedOn :: !(Maybe Day)
    , contractTerms :: !(Maybe AgreedTerms)
    , settlementsByPayment :: !(Map (LineKey, Id 'KJournal) Settlement)
    -- ^ 予定の回と仕訳の対応付け（取り消したものは含まない）
    , contractApportionments :: ![Apportionment]
    -- ^ 前払・前受の期間配分（番号の順。終えたもの・取り消したものも残る）
    }
    deriving stock (Data, Eq, Generic, Show)


-- | 契約書などの証憑（識別子の順）。
contractEvidence :: Contract -> [EvidenceId]
contractEvidence = Set.toAscList . linkedEvidence


-- | 予定の回と仕訳の対応付け（回の順。同じ回の中は仕訳の識別子の順）。
contractSettlements :: Contract -> [Settlement]
contractSettlements = Map.elems . settlementsByPayment


-- | 次に記録する期間配分の番号。
nextApportionmentNumber :: Contract -> Int
nextApportionmentNumber = (+ 1) . maximum . (0 :) . map apportionmentNumber . contractApportionments


-- | その日に有効か（開始日以降、解約日より前。期間満了日は含む）。
isActiveOn :: Day -> Contract -> Bool
isActiveOn day c =
    contractStartsOn input <= day
        && maybe True (day <=) (contractEndsOn input)
        && maybe True (day <) (terminatedOn c)
    where
        input = contractContent c


{- | 解約・更新拒否の申出期限。期間の定めがなければ 'Nothing'。
申出期限を過ぎると自動更新が確定するため、期限エンジン（6.27）の対象になる。
-}
noticeDeadline :: Contract -> Maybe Day
noticeDeadline c =
    fmap
        (\end -> addDays (negate (toInteger (contractNoticeDays input))) end)
        (contractEndsOn input)
    where
        input = contractContent c


{- | 期間内の支払予定日。初回支払日から周期ごとに生成し、
契約終了日・解約日を過ぎた分は含めない。
-}
paymentDaysBetween :: Day -> Day -> Contract -> [Day]
paymentDaysBetween from end c = case contractPayment input of
    Nothing -> []
    Just terms ->
        takeWhile (<= limit)
            . dropWhile (< from)
            $ [ addGregorianMonthsClip (toInteger (n * cycleMonths (paymentCycle terms))) (firstPaymentOn terms)
              | n <- [0 ..]
              ]
    where
        input = contractContent c
        limit =
            minimum
                (end : maybe [] pure (contractEndsOn input) <> maybe [] (\d -> [addDays (-1) d]) (terminatedOn c))


-- | 契約の返済の予定。条件を記録していなければ 'Nothing'。
contractSchedule :: BusinessCalendar -> Contract -> Maybe (Either [ScheduleError] [PlannedLine])
contractSchedule calendar = fmap (agreedSchedule calendar Nothing) . contractTerms
