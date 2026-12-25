-- | 期日と仕訳の対応付けの判断。
module Domain.Contract.Matching
    ( BasisInput (..)
    , effectiveSettlements
    , assignSettlement
    , withdrawSettlement
    )
where

import Control.Monad (when)
import Data.Bifunctor (first)
import Data.Data (Data)
import Data.Foldable (find)
import Data.List.NonEmpty (NonEmpty)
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
import Domain.Shared.Reason (Reason)
import Domain.Shared.Validation (check, toEither)


-- | 充てた順序や内訳の根拠の、利用者の選び方。法令の規則は、支払いの日から決まる。
data BasisInput = ByContract | ByAgreement Reason | ByLaw
    deriving stock (Data, Eq, Generic, Show)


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
    schedule <- first (map TermsRejected) (agreedSchedule (businessCalendar context) Nothing agreed)
    planned <- rejecting (maybe (Left (NoSuchPayment key)) Right (find ((== key) . lineKey) schedule))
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
        lending
        (snd <$> order)
        journal
        (settlementsBy entry state)
        planned
        earlier
        recorded of
        [] -> Right (SettlementAssigned i recorded)
        problems -> Left (map SettlementRejected problems)
    where
        rejecting = first (pure . SettlementRejected)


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
