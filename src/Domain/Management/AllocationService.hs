-- | 配賦額の計算と、配賦の下書き（設計書 6.24.6、MG14・MG15）。確定はしない。
module Domain.Management.AllocationService
    ( BasisValue (..)
    , AllocationResult (..)
    , AllocationLineResult (..)
    , calculateAllocation
    , allocationPostingKey
    , draftAllocation
    , allocationEntries
    , allocationSourceAmount
    )
where

import Control.Monad (when)
import Data.Bifunctor (bimap, first)
import Data.Data (Data)
import Data.Foldable (for_, toList)
import Data.List (sortOn, zip4, zipWith4)
import Data.Map.Strict (Map)
import Data.Ord (Down (..))
import Data.Text (Text)
import Data.Time.Calendar (Day)
import GHC.Generics (Generic)

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T
import Data.UUID.Types qualified as UUID

import Domain.Book.Account (Side (..))
import Domain.Ledger.JournalEntry
import Domain.Management.AllocationRule
import Domain.Management.Context
import Domain.Management.Error
import Domain.Management.State
import Domain.Management.Tags
import Domain.Shared.Id (Id (..))
import Domain.Shared.Money (functionalMoney, mkPositive)


-- | 配賦先ごとの基準の値と、その出典・測定日。
data BasisValue = BasisValue {
    bvTarget :: LineTags
    , bvValue :: Rational
    , bvSource :: Text
    , bvMeasuredOn :: Day
    }
    deriving stock (Data, Eq, Generic, Show)


-- | 配賦の1行：丸める前の値・結果・端数の配分を記録する（MG14）。
data AllocationLineResult = AllocationLineResult {
    alTarget :: LineTags
    , alBasisValue :: Rational
    , alExact :: Rational
    , alAmount :: Integer
    , alRemainderBonus :: Bool
    }
    deriving stock (Data, Eq, Generic, Show)


data AllocationResult = AllocationResult {
    arRule :: AllocationId
    , arVersionFrom :: Day
    , arPeriod :: PeriodKey
    , arSourceAmount :: Integer
    , arLines :: [AllocationLineResult]
    }
    deriving stock (Data, Eq, Generic, Show)


{- | 配賦額の計算（6.24.6、MG14）。

丸める前は有理数で持ち、切り捨ての端数は小数部の大きい順
（同順位は配賦先の順）に1ずつ配る。合計は配賦元に一致し、
配賦額は非負になる。配賦元が負・基準が負・基準の欠落・
基準の合計が0の場合は拒否する。
-}
calculateAllocation
    :: AllocationRule
    -> Day
    -> PeriodKey
    -> Integer
    -> [BasisValue]
    -> Either [ManagementError] AllocationResult
calculateAllocation rule day period amount basisValues = do
    version <-
        maybe
            (Left [AllocationVersionNotFound (allocationId rule) day])
            Right
            (allocationVersionAt day rule)
    let
        targets = toList (avTargets version)
    weights <- validateBasis amount targets basisValues
    pure
        AllocationResult {
            arRule = allocationId rule
            , arVersionFrom = avEffectiveFrom version
            , arPeriod = period
            , arSourceAmount = amount
            , arLines = distribute amount (zip targets weights)
            }


-- | 配賦先ごとの基準の値（配賦先の順）。
validateBasis :: Integer -> [LineTags] -> [BasisValue] -> Either [ManagementError] [Rational]
validateBasis amount targets basisValues
    | null errors = Right weights
    | otherwise = Left errors
    where
        byTarget = Map.fromList [(bvTarget b, bvValue b) | b <- basisValues]
        weights = [Map.findWithDefault 0 target byTarget | target <- targets]
        errors =
            [AllocationSourceNegative amount | amount < 0]
                <> [AllocationBasisMissing target | target <- targets, Map.notMember target byTarget]
                <> [AllocationBasisNegative target w | (target, w) <- zip targets weights, w < 0]
                <> [AllocationBasisTotalZero | sum weights <= 0]


-- | 基準の比で分ける。基準の合計は正であること。
distribute :: Integer -> [(LineTags, Rational)] -> [AllocationLineResult]
distribute amount weighted = zipWith4 toLine [0 ..] weighted exacts floors
    where
        total = sum (map snd weighted)
        exacts = [fromInteger amount * w / total | (_, w) <- weighted]
        floors = map floor exacts
        remainder = fromInteger (amount - sum floors)
        ranked =
            sortOn
                (\(i, (target, _), exact, whole) -> (Down (exact - fromInteger whole), target, i))
                (zip4 [0 ..] weighted exacts floors)
        bonuses = Set.fromList [i | (i, _, _, _) <- take remainder ranked]
        toLine :: Int -> (LineTags, Rational) -> Rational -> Integer -> AllocationLineResult
        toLine i (target, w) exact whole =
            AllocationLineResult {
                alTarget = target
                , alBasisValue = w
                , alExact = exact
                , alAmount = if hasBonus then whole + 1 else whole
                , alRemainderBonus = hasBonus
                }
            where
                hasBonus = i `Set.member` bonuses


{- | 費用配賦の下書きを作る（6.24.6、MG14・MG15）。

配賦元の金額は、その期間に確定した仕訳のうち配賦元の科目・割当に
一致する明細の借方−貸方。配賦先へ借方、配賦元へ貸方の下書きを
作り、確定は利用者が行う。同じ規則・同じ期間の下書き・確定が
既にあれば作らない（やり直しは前の配賦を取り消してから）。
-}
draftAllocation
    :: ManagementContext
    -> EntryId
    -> AllocationId
    -> PeriodKey
    -> Day
    -> [BasisValue]
    -> ManagementState
    -> Either [ManagementError] (JournalEvent, AllocationResult)
draftAllocation ctx newEntry i period day basisValues state = do
    rule <- maybe (Left [AllocationNotFound i]) Right (findAllocation i state)
    version <- maybe (Left [AllocationVersionNotFound i day]) Right (allocationVersionAt day rule)
    for_ (Map.lookup (i, period) (allocationEntries (managementLedger ctx))) \existing ->
        Left [AllocationAlreadyDrafted i period (entryId existing)]
    let
        amount = allocationSourceAmount (managementLedger ctx) state i version period
    when (amount <= 0) (Left [AllocationSourceNotPositive amount])
    result <- calculateAllocation rule day period amount basisValues
    lines' <- allocationLines version result
    event <-
        bimap (pure . DraftRejected) JournalDrafted $
            createDraftEntry
                newEntry
                DraftInput {
                    diKind = Regular
                    , diDate = day
                    , diDescription = "費用配賦"
                    , diLines = lines'
                    , diOrigin = FromAllocation i period
                    , diPostingKey = Just (allocationPostingKey i period)
                    , diReversal = Nothing
                    }
    pure (event, result)


-- | 規則と期間ごとの、会計上の効果を持つ仕訳か下書き（取り消したものは含まない）。
allocationEntries :: LedgerState -> Map (AllocationId, PeriodKey) JournalEntry
allocationEntries = standingEntries \case
    FromAllocation i period -> Just (i, period)
    _ -> Nothing


{- | 配賦元の金額：その期間に確定した仕訳のうち、配賦元の科目・割当に一致する明細の借方−貸方。

税区分は割当に含めない。この規則の配賦とその取消は数えない。取消の日付が別の期間でも、やり直す配賦の
元の金額が変わらないようにするため（MG15）。
-}
allocationSourceAmount
    :: LedgerState -> ManagementState -> AllocationId -> AllocationVersion -> PeriodKey -> Integer
allocationSourceAmount ledger state i version period =
    sum
        [ signedAmount line
        | entry <- findPostedEntries ledger
        , periodKeyOfDay (accountingDate entry) == period
        , not (isOwn entry)
        , line <- journalLines entry
        , lineAccount line == avSourceAccount version
        , withoutTax (effectiveTags state entry line) == withoutTax (avSourceTags version)
        ]
    where
        isOwn entry = case origin entry of
            FromAllocation rule _ -> rule == i
            ReversalOf original _ -> maybe False isOwn (findEntry original ledger)
            _ -> False


-- | 配賦先への借方（配賦額が零の先は除く）と、配賦元への貸方。
allocationLines :: AllocationVersion -> AllocationResult -> Either [ManagementError] [LineInput]
allocationLines version result = do
    debits <- traverse toDebit (filter ((> 0) . alAmount) (arLines result))
    credit <- lineOf (avSourceAccount version) Credit (avSourceTags version) (arSourceAmount result)
    pure (debits <> [credit])
    where
        toDebit line = lineOf targetAccount Debit (alTarget line) (alAmount line)
        targetAccount = case avPresentation version of
            SameLineAllocation -> avSourceAccount version
            ReclassifyAllocation account -> account
        lineOf account side tags amount = do
            positive <- first (const [AllocationSourceNotPositive amount]) (mkPositive (functionalMoney amount))
            pure
                LineInput {
                    liAccount = account
                    , liSubaccount = Nothing
                    , liSide = side
                    , liAmount = positive
                    , liCounterparty = Nothing
                    , liDueDate = Nothing
                    , liMemo = Nothing
                    , liResource = Nothing
                    , liTags = tags
                    }


-- | 配賦の転記キー（MG15：同じ規則・同じ期間の確定は高々一つ）。
allocationPostingKey :: AllocationId -> PeriodKey -> PostingKey
allocationPostingKey (Id u) period =
    PostingKey
        ( "allocation/"
            <> UUID.toText u
            <> "/"
            <> T.show (periodKeyYear period)
            <> "-"
            <> T.show (periodKeyMonth period)
        )
