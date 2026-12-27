-- | 期日と仕訳の対応付けの判断。
module Domain.Contract.Matching
    ( BasisInput (..)
    , basisInputOf
    , exceedingBeside
    , effectiveSettlements
    , assignSettlement
    , withdrawSettlement
    )
where

import Control.Monad (when)
import Data.Bifunctor (first)
import Data.Data (Data)
import Data.Either (rights)
import Data.Foldable (find)
import Data.List.NonEmpty (NonEmpty)
import Data.Maybe (listToMaybe, mapMaybe)
import GHC.Generics (Generic)

import Domain.Contract.Agreement
import Domain.Contract.Content
import Domain.Contract.Context
import Domain.Contract.Progress
import Domain.Contract.Record
import Domain.Contract.Schedule
import Domain.Contract.Settlement
import Domain.Contract.State
import Domain.Shared.Id
import Domain.Shared.Money (Money (..))
import Domain.Shared.Reason (Reason)
import Domain.Shared.Validation (check, toEither)


-- | 充てた順序や内訳の根拠の、利用者の選び方。法令の規則は、支払いの日から決まる。
data BasisInput = ByContract | ByAgreement Reason | ByLaw
    deriving stock (Data, Eq, Generic, Show)


basisInputOf :: AllocationBasis -> BasisInput
basisInputOf = \case
    AgreedInContract -> ByContract
    AgreedByParties reason -> ByAgreement reason
    StatutoryOrder _ -> ByLaw


{- | その回に充てた対応付けのうち、今も有効なもの。

取り消した仕訳・捨てた下書きと、明細が内訳を支えなくなったものは数えない。
確定を待つ下書きは数える（同じ残りから、二つ目の候補を作らないため）。
-}
effectiveSettlements :: ContractContext -> AgreedTerms -> LineKey -> Contract -> [Settlement]
effectiveSettlements context agreed key c =
    [ settlement
    | settlement <- contractSettlements c
    , settledLine settlement == key
    , ownsPayment
        ( deriveMatchStanding
            (side (agreedTerms agreed))
            (settlingJournal context (settledBy settlement))
            settlement
        )
    ]


{- | 期日と仕訳を結び付ける。

内訳を言わなければ明細から決め、充当の順は、契約・合意・法定のどれによるかを根拠として残す。
-}
assignSettlement
    :: ContractContext
    -> ContractId
    -> LineKey
    -> Id 'KJournal
    -> Maybe (NonEmpty SettlementPart)
    -> BasisInput
    -> ContractState
    -> Either [ContractError] ContractEvent
assignSettlement context i key entry parts basis state = do
    (c, agreed) <- requireTerms i state
    journal <-
        rejecting (maybe (Left (SettlingJournalNotFound entry)) Right (settlingJournal context entry))
    planned <- plannedLineSeen context i key agreed
    let
        lending = side (agreedTerms agreed)
        earlier = effectiveSettlements context agreed key c
        order = statutoryOrder context (journalOn journal)
    recorded <- rejecting do
        when (any (isMatch key entry) (contractSettlements c)) (Left (AlreadyMatched key entry))
        when
            (journalOn journal < openingOn (opening (agreedTerms agreed)))
            (Left (PaidBeforeOpening (journalOn journal)))
        chosen <- maybe (exactParts lending entry journal (owedFor planned earlier)) Right parts
        grounds <- case basis of
            ByContract -> Right AgreedInContract
            ByAgreement reason -> Right (AgreedByParties reason)
            ByLaw -> maybe (Left (NoStatutoryOrder (journalOn journal))) (Right . StatutoryOrder . fst) order
        Right (Settlement key entry chosen grounds)
    case validateSettlement
        (contractOccasion context)
        lending
        (if hasSeenTerms context i then FollowsOrder (snd <$> order) else OrderNotKnown)
        journal
        (settlementsBy entry state)
        planned
        earlier
        recorded of
        [] -> Right (SettlementAssigned i recorded)
        problems -> Left (map SettlementRejected problems)
    where
        rejecting = first (pure . SettlementRejected)


{- | 予定の回。条件が並行して変わっていれば、書いた人の見た条件での回を探す。

繰上返済で回がなくなっていても、払った額は事実なので、対応付けを断らない（eyrie の設計書 8.4「返済の条件と記帳」）。
-}
plannedLineSeen
    :: ContractContext -> ContractId -> LineKey -> AgreedTerms -> Either [ContractError] PlannedLine
plannedLineSeen context i key agreed = do
    now <- planOf agreed
    let
        earlier = if hasSeenTerms context i then [] else rights (map planOf (earlierTerms agreed))
    maybe
        (Left [SettlementRejected (NoSuchPayment key)])
        Right
        (listToMaybe (mapMaybe (find ((== key) . lineKey)) (now : earlier)))
    where
        planOf = first (map TermsRejected) . agreedSchedule (businessCalendar context) Nothing


-- | 書いた人が知らなかった対応付け。
unseenSettlements :: ContractContext -> ContractId -> LineKey -> [Settlement] -> [Settlement]
unseenSettlements context i key = filter (not . hasSeenSettlement context i key . settledBy)


{- | 合わせると予定の額を超える、書いた人の知らない対応付け。二台で一つの回を二重に対応付けた疑いなので、人が選ぶ。

一台で予定より多く充てることは、当事者の合意があればできるので、知っていた対応付けは数えない。
-}
exceedingBeside :: ContractContext -> ContractId -> Settlement -> ContractState -> [Settlement]
exceedingBeside context i added state = case requireTerms i state of
    Right (c, agreed)
        | Right planned <- plannedLineSeen context i key agreed ->
            let
                others = filter ((/= settledBy added) . settledBy) (effectiveSettlements context agreed key c)
                exceeds purpose limit =
                    sum (map (settledFor purpose) (added : others)) > minor limit
            in
                [ other
                | exceeds Interest (interestAmount planned) || exceeds Principal (principal planned)
                , other <- unseenSettlements context i key others
                ]
    _ -> []
    where
        key = settledLine added


withdrawSettlement
    :: ContractId
    -> LineKey
    -> Id 'KJournal
    -> Reason
    -> ContractState
    -> Either [ContractError] ContractEvent
withdrawSettlement i key entry r state = do
    c <- requireContract i state
    SettlementWithdrawn i key entry r
        <$ toEither
            ( check
                (any (isMatch key entry) (contractSettlements c))
                (SettlementRejected (SettlementNotMatched key entry))
            )


isMatch :: LineKey -> Id 'KJournal -> Settlement -> Bool
isMatch key entry s = settledLine s == key && settledBy s == entry
