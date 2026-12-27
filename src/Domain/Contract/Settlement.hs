{- | 予定の回と、実際の入出金を記録した仕訳の対応付け（設計書 6.34.2・6.34.3, FR-SCH-006・007）。

予定も仕訳も書き換えない。どの明細のいくらを、費用・利息・元本のどれに充てたかと、その根拠だけを記録する。
対応付けは「契約・回・仕訳」の組で一つに決まるので、別の識別子を持たない。
-}
module Domain.Contract.Settlement
    ( SettlementPurpose (..)
    , AllocationBasis (..)
    , SettlementPart (..)
    , Settlement (..)
    , settledFor
    , JournalStanding (..)
    , SettlingJournal (..)
    , settlingSide
    , isSupportedBy
    , SettlementError (..)
    , StatutoryCheck (..)
    , validateSettlement
    , Owed (..)
    , owedFor
    , owedTotal
    , splitInOrder
    , exactParts
    )
where

import Data.Data (Data)
import Data.List.NonEmpty (NonEmpty (..), nonEmpty)
import Data.Map.Strict (Map)
import Data.Time.Calendar (Day)
import GHC.Generics (Generic)

import Data.Map.Strict qualified as Map

import Domain.Book.Account (Side (..))
import Domain.Contract.Purpose (SettlementPurpose (..))
import Domain.Contract.Schedule
import Domain.LegalRule.Ref (LegalRuleRef)
import Domain.Shared.Id (Id, Kind (KJournal))
import Domain.Shared.Money (Money (..), Positive, toMoney)
import Domain.Shared.Occasion (Occasion (..))
import Domain.Shared.Reason (Reason)


-- | 充てた順序や内訳の根拠。
data AllocationBasis
    = -- | 契約の定め（予定どおりの内訳を含む）
      AgreedInContract
    | -- | 支払いのときの当事者の合意と、その内容
      AgreedByParties Reason
    | -- | 合意がないときの法令の順序
      StatutoryOrder LegalRuleRef
    deriving stock (Data, Eq, Generic, Show)


data SettlementPart = SettlementPart {
    partPurpose :: SettlementPurpose
    , partLine :: Int
    -- ^ 仕訳の明細の番号
    , partAmount :: Positive
    }
    deriving stock (Data, Eq, Generic, Show)


data Settlement = Settlement {
    settledLine :: LineKey
    , settledBy :: Id 'KJournal
    , settlementParts :: NonEmpty SettlementPart
    , settlementBasis :: AllocationBasis
    }
    deriving stock (Data, Eq, Generic, Show)


-- | その用途に充てた額。
settledFor :: SettlementPurpose -> Settlement -> Integer
settledFor purpose settlement =
    sum
        [ minor (toMoney (partAmount part))
        | part <- foldr (:) [] (settlementParts settlement)
        , partPurpose part == purpose
        ]


-- | 仕訳が今、実績として数えられるか。
data JournalStanding
    = -- | 下書き。確定するまで実績に数えない
      StandsAsDraft
    | StandsPosted
    | -- | 取り消された（訂正で置き換えられたものを含む）
      StandsCancelled
    deriving stock (Eq, Show)


-- | 対応付けの判断に使う、仕訳の今の姿。
data SettlingJournal = SettlingJournal {
    journalStanding :: JournalStanding
    , journalOn :: Day
    , journalAmounts :: Map Int (Side, Positive)
    }
    deriving stock (Eq, Show)


-- | 返済を表す明細の向き。貸付の返済は貸付金と受取利息の貸方、借入の返済は借入金と支払利息の借方に立つ。
settlingSide :: FinancingSide -> Side
settlingSide = \case
    Lent -> Credit
    Borrowed -> Debit


{- | 記録した内訳を、仕訳の今の明細が支えているか。

下書きの間は明細を直せるので、対応付けたときには合っていた内訳が、後で明細の額を超えることがある。
-}
isSupportedBy :: FinancingSide -> SettlingJournal -> Settlement -> Bool
isSupportedBy side' journal settlement =
    and
        [ maybe
            False
            (\(on, amount) -> on == settlingSide side' && used <= minor (toMoney amount))
            (Map.lookup n (journalAmounts journal))
        | (n, used) <- Map.toList (usedLines [settlement])
        ]


usedLines :: [Settlement] -> Map Int Integer
usedLines settlements =
    Map.fromListWith
        (+)
        [ (partLine part, minor (toMoney (partAmount part)))
        | settlement <- settlements
        , part <- foldr (:) [] (settlementParts settlement)
        ]


data SettlementError
    = -- | 予定にない回
      NoSuchPayment LineKey
    | SettlingJournalNotFound (Id 'KJournal)
    | SettlingJournalCancelled (Id 'KJournal)
    | -- | 同じ回に同じ仕訳を、すでに対応付けている
      AlreadyMatched LineKey (Id 'KJournal)
    | SettlementNotMatched LineKey (Id 'KJournal)
    | SettlingLineNotFound (Id 'KJournal) Int
    | -- | 返済を表す向きではない明細（例：借入の返済に、借入金の貸方）
      SettlingLineOnWrongSide (Id 'KJournal) Int
    | -- | 明細の額を超える（PS6）：明細の番号・充てられる残り・充てようとした額
      SettlingLineExceeded (Id 'KJournal) Int Integer Integer
    | -- | 法令の順序で先に充てるものが残っている
      OrderNotFollowed SettlementPurpose SettlementPurpose
    | -- | 法令の順序の規則を帳簿に採用していない
      NoStatutoryOrder Day
    | -- | 予定の額より多い。超えた分を何に充てたかは、当事者の合意か契約の定めで示す
      MoreThanOwed Integer Integer
    | NothingOwed LineKey
    | -- | この回の候補から作った仕訳がすでにある（PS5）
      CandidateAlreadyMade ScheduleItem (Id 'KJournal)
    | -- | 予定の内訳と同じ額の明細を、一通りに決められない
      PartsNotObvious (Id 'KJournal)
    | PaidBeforeOpening Day
    | -- | 内訳にある用途の科目が指定されていない
      NoAccountFor SettlementPurpose
    | -- | その日に見越し・繰り延べる利息がない
      NoInterestToAccrue Day
    deriving stock (Data, Eq, Generic, Show)


-- | 一つの回で、まだ充てられていない額（予定の額を超えて充てたときは 0）。
data Owed = Owed {
    owedInterest :: Integer
    , owedPrincipal :: Integer
    }
    deriving stock (Eq, Show)


owedTotal :: Owed -> Integer
owedTotal owed = owedInterest owed + owedPrincipal owed


owedFor :: PlannedLine -> [Settlement] -> Owed
owedFor line settlements =
    Owed (left Interest (interestAmount line)) (left Principal (principal line))
    where
        left purpose planned = max 0 (minor planned - sum (map (settledFor purpose) settlements))


-- | 法令の順序で充てたことを、確かめられるか。
data StatutoryCheck
    = -- | 採用した規則の順序（なければ 'Nothing'）で確かめる
      FollowsOrder (Maybe (NonEmpty SettlementPurpose))
    | -- | 書いた人の知らない条件の変更があり、そのときの残りの額が違う
      OrderNotKnown
    deriving stock (Eq, Show)


{- | 対応付けが成り立つか。

仕訳の取消は後からいつでもできるので、受け取った対応付けでは断る理由にしない。取り消した仕訳は、実績に数えない。
@others@ は同じ仕訳を使うほかの対応付け（契約を問わない）、@earlier@ は同じ回に充てた有効な対応付け。
-}
validateSettlement
    :: Occasion
    -> FinancingSide
    -> StatutoryCheck
    -> SettlingJournal
    -> [Settlement]
    -> PlannedLine
    -> [Settlement]
    -> Settlement
    -> [SettlementError]
validateSettlement occasion side' statutory journal others planned earlier settlement =
    [ SettlingJournalCancelled entry
    | occasion == Recording
    , journalStanding journal == StandsCancelled
    ]
        <> foldMap lineErrors (Map.toList (usedLines [settlement]))
        <> orderErrors
    where
        entry = settledBy settlement
        taken = usedLines others
        lineErrors (n, wanted) = case Map.lookup n (journalAmounts journal) of
            Nothing -> [SettlingLineNotFound entry n]
            Just (on, amount)
                | on /= settlingSide side' -> [SettlingLineOnWrongSide entry n]
                | wanted > available -> [SettlingLineExceeded entry n available wanted]
                | otherwise -> []
                where
                    available = minor (toMoney amount) - Map.findWithDefault 0 n taken
        -- 後のものに充てたなら、先のものが残っていてはならない
        orderErrors = case (settlementBasis settlement, statutory) of
            (StatutoryOrder _, FollowsOrder Nothing) -> [NoStatutoryOrder (journalOn journal)]
            (StatutoryOrder _, FollowsOrder (Just order)) ->
                take
                    1
                    [ OrderNotFollowed first later
                    | (first, afterwards) <- followedBy (foldr (:) [] order)
                    , stillOwed first > 0
                    , later <- afterwards
                    , settledFor later settlement > 0
                    ]
            _ -> []
        followedBy = \case
            [] -> []
            x : rest -> (x, rest) : followedBy rest
        stillOwed purpose = case purpose of
            Fees -> 0
            Interest -> owedInterest left
            Principal -> owedPrincipal left
        left = owedFor planned (settlement : earlier)


{- | 受け取った額を、決められた順に充てる。

予定の額を超えた分は、何に充てたのかを額だけからは決められないので断る。
-}
splitInOrder
    :: NonEmpty SettlementPurpose
    -> Owed
    -> Integer
    -> Either SettlementError [(SettlementPurpose, Integer)]
splitInOrder order owed received
    | received > owedTotal owed = Left (MoreThanOwed (owedTotal owed) received)
    | otherwise = Right (filter ((> 0) . snd) (go (foldr (:) [] order) received))
    where
        go purposes left = case purposes of
            [] -> []
            purpose : rest ->
                let
                    paid = min left (due purpose)
                in
                    (purpose, paid) : go rest (left - paid)
        due = \case
            Fees -> 0
            Interest -> owedInterest owed
            Principal -> owedPrincipal owed


{- | 残っている利息と元本に、それぞれちょうど同じ額の明細を当てる。

候補が二つ以上あれば、どちらかを選ばずに断る（誤った対応付けを黙って作らない）。
-}
exactParts
    :: FinancingSide
    -> Id 'KJournal
    -> SettlingJournal
    -> Owed
    -> Either SettlementError (NonEmpty SettlementPart)
exactParts side' entry journal owed =
    maybe (Left (PartsNotObvious entry)) Right (traverse only wanted >>= nonEmpty >>= distinct)
    where
        wanted = filter ((> 0) . snd) [(Interest, owedInterest owed), (Principal, owedPrincipal owed)]
        only (purpose, amount) = case [ SettlementPart purpose n positive
                                      | (n, (on, positive)) <- Map.toList (journalAmounts journal)
                                      , on == settlingSide side'
                                      , minor (toMoney positive) == amount
                                      ] of
            [part] -> Just part
            _ -> Nothing
        distinct parts
            | Map.size (usedLines [Settlement OpeningInterest entry parts AgreedInContract]) == length parts =
                Just parts
            | otherwise = Nothing
