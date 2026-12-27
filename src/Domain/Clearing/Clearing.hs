{-# LANGUAGE PatternSynonyms #-}

{- | 消込エンティティ（設計書 6.9.2）。

集約ルートは 'Clearing'、子は充当 'Allocation'。どちらも構成子を公開しない。
充当は 'createClearing' でルートと一緒にしか作れず、作成後に変えられるのはルートの状態（取消）だけである。
消込の訂正は、旧消込の取消と新しい消込の作成で表し、旧消込の内容は履歴として残る（C6）。
-}
module Domain.Clearing.Clearing
    ( ClearingId
    , ClearingInput (..)
    , AllocationInput (..)
    , ClearingError (..)
    , ClearingStatus (..)
    , OpenItemKind (..)

      -- * 子
    , Allocation
    , origination
    , resolution
    , allocatedAmount

      -- * 集約ルート
    , Clearing
    , clearingId
    , clearingAccount
    , appliedOn
    , allocations
    , allocationList
    , clearedAmount
    , memo
    , replaces
    , clearingStatus
    , createClearing
    , cancelClearing
    , isCancelled
    , calculateAllocatedOn

      -- * 状態
    , ClearingState
    , emptyClearingState
    , findClearing
    , findAllClearings
    , findAllClearingIds
    , findActiveClearingsOn
    , ClearingEvent (..)
    , applyEvent
    , ClearingContent
    , clearingContent
    , contentHasMemo
    , uniteClearing
    , withoutReplaced
    , namingRepresentatives
    )
where

import Data.Containers.ListUtils (nubOrd)
import Data.Data (Data)
import Data.List (sort, sortOn)
import Data.List.NonEmpty (NonEmpty)
import Data.Map.Strict (Map)
import Data.Text (Text)
import Data.Time.Calendar (Day)
import GHC.Generics (Generic)

import Data.List.NonEmpty qualified as NE
import Data.Map.Strict qualified as Map
import Data.Text qualified as T

import Domain.Book.Account (AccountId)
import Domain.Period.FiscalYear (PeriodId)
import Domain.Shared.Id
import Domain.Shared.Money
import Domain.Shared.Reason


type ClearingId = Id 'KClearing


data AllocationInput = AllocationInput {
    aiOrigination :: LineId
    , aiResolution :: LineId
    , aiAmount :: Positive
    }
    deriving stock (Data, Eq, Generic, Show)


data ClearingInput = ClearingInput {
    ciAccount :: AccountId
    , ciAppliedOn :: Day
    , ciAllocations :: [AllocationInput]
    , ciMemo :: Maybe Text
    }
    deriving stock (Data, Eq, Generic, Show)


data ClearingError
    = DuplicateClearingId ClearingId
    | ClearingNotFound ClearingId
    | AlreadyCancelled ClearingId
    | NoAllocations
    | SameLineOnBothSides LineId
    | DuplicatePair LineId LineId
    | NotOpenItemAccount AccountId
    | NotOpenItem LineId
    | WrongAccount LineId
    | WrongKind LineId OpenItemKind
    | OverClearing LineId Integer Integer
    | AppliedBeforeLine LineId Day
    | AppliedInClosedPeriod PeriodId
    | AppliedOutsideFiscalYears Day
    deriving stock (Data, Eq, Generic, Ord, Show)


-- | 未消込明細の種類。科目の通常残高側の明細が発生側、反対側が解消側（設計書 6.9.1）。
data OpenItemKind = Origination | Resolution
    deriving stock (Data, Eq, Generic, Ord, Show)


data ClearingStatus = Active | Cancelled Reason
    deriving stock (Data, Eq, Generic, Show)


data Allocation = Allocation LineId LineId Positive
    deriving stock (Data, Eq, Generic, Show)


pattern AllocationView :: LineId -> LineId -> Positive -> Allocation
pattern AllocationView {origination, resolution, allocatedAmount} <-
    Allocation origination resolution allocatedAmount


data Clearing = Clearing {
    clearingId :: ClearingId
    , clearingAccount :: AccountId
    , appliedOn :: Day
    , allocations :: NonEmpty Allocation
    , memo :: Maybe Text
    , replaces :: Maybe ClearingId
    , clearingStatus :: ClearingStatus
    }
    deriving stock (Data, Eq, Generic, Show)


data ClearingState = ClearingState {
    clearings :: !(Map ClearingId Clearing)
    , unitedInto :: !(Map ClearingId ClearingId)
    -- ^ 並行して記録された、まったく同じ消込の識別子と、代表の識別子。数えるのは代表だけ
    }
    deriving stock (Data, Eq, Generic, Show)


data ClearingEvent
    = ClearingRecorded Clearing
    | ClearingCancelled ClearingId Reason
    deriving stock (Data, Eq, Generic, Show)


-- | 消し込んだ金額の合計。
clearedAmount :: Clearing -> Integer
clearedAmount = sum . map (minor . toMoney . allocatedAmount) . allocationList


allocationList :: Clearing -> [Allocation]
allocationList = NE.toList . allocations


{- | 消込を作る。充当は必ずここでルートと一緒に作られる。
ルート自身で判断できる規則（充当が空でない、同じ明細を両側に置かない、同じ組を重ねない）をここで守る。
-}
createClearing :: ClearingId -> Maybe ClearingId -> ClearingInput -> Either [ClearingError] Clearing
createClearing i replaced ci = case NE.nonEmpty (ciAllocations ci) of
    Nothing -> Left [NoAllocations]
    Just inputs
        | not (null errs) -> Left errs
        | otherwise ->
            Right
                Clearing {
                    clearingId = i
                    , clearingAccount = ciAccount ci
                    , appliedOn = ciAppliedOn ci
                    , allocations = NE.map toAllocation inputs
                    , memo = ciMemo ci
                    , replaces = replaced
                    , clearingStatus = Active
                    }
        where
            pairs = [(aiOrigination a, aiResolution a) | a <- NE.toList inputs]
            errs =
                [SameLineOnBothSides o | (o, r) <- nubOrd pairs, o == r]
                    <> [DuplicatePair o r | (o, r) <- nubOrd pairs, length (filter (== (o, r)) pairs) > 1]
    where
        toAllocation a = Allocation (aiOrigination a) (aiResolution a) (aiAmount a)


-- | 取り消す。取り消した消込も充当も消さず、理由とともに残す（C5）。
cancelClearing :: Reason -> Clearing -> Either [ClearingError] Clearing
cancelClearing r c
    | isCancelled c = Left [AlreadyCancelled (clearingId c)]
    | otherwise = Right c {clearingStatus = Cancelled r}


isCancelled :: Clearing -> Bool
isCancelled c = case clearingStatus c of
    Cancelled _ -> True
    Active -> False


-- | この消込が明細に充当している金額。取り消されていれば 0。
calculateAllocatedOn :: LineId -> Clearing -> Integer
calculateAllocatedOn l c
    | isCancelled c = 0
    | otherwise =
        sum
            [ minor (toMoney amount) | AllocationView from to amount <- allocationList c, from == l || to == l
            ]


emptyClearingState :: ClearingState
emptyClearingState = ClearingState Map.empty Map.empty


findAllClearings :: ClearingState -> [Clearing]
findAllClearings = Map.elems . clearings


-- | 消込の識別子（消込の中身をたどらない）。
findAllClearingIds :: ClearingState -> [ClearingId]
findAllClearingIds = Map.keys . clearings


findClearing :: ClearingId -> ClearingState -> Maybe Clearing
findClearing i state = Map.lookup (Map.findWithDefault i i (unitedInto state)) (clearings state)


-- | 明細に充当している有効な消込（適用日順）。
findActiveClearingsOn :: LineId -> ClearingState -> [Clearing]
findActiveClearingsOn l state =
    sortOn
        (\c -> (appliedOn c, clearingId c))
        [c | c <- findAllClearings state, calculateAllocatedOn l c > 0]


-- | 検証済みのイベントを反映する。検証はしない（設計書 4.3 規則1）。
applyEvent :: ClearingState -> ClearingEvent -> ClearingState
applyEvent state = \case
    ClearingRecorded c -> state {clearings = Map.insert (clearingId c) c (clearings state)}
    ClearingCancelled i r ->
        state {
            clearings =
                Map.adjust
                    (\c -> c {clearingStatus = Cancelled r})
                    (Map.findWithDefault i i (unitedInto state))
                    (clearings state)
            }


-- | 訂正した元の消込を外した内容。取消の後の、新しい消込としての判断に使う。
withoutReplaced :: Clearing -> Clearing
withoutReplaced c = c {replaces = Nothing}


-- | 取消・訂正が指す消込を、まとめた組の代表に読み替える。同じ組を、別の識別子で指した二つの取消を見落とさない。
namingRepresentatives :: ClearingState -> ClearingEvent -> ClearingEvent
namingRepresentatives state = \case
    ClearingRecorded c -> ClearingRecorded c {replaces = representative <$> replaces c}
    ClearingCancelled i r -> ClearingCancelled (representative i) r
    where
        representative i = Map.findWithDefault i i (unitedInto state)


{- | 消込の内容：科目・適用日・充当（順によらない）・メモの有無・訂正した元の消込。

メモの文は抹消できるので、同じ内容かどうかを、文では決めない。
-}
type ClearingContent = (AccountId, Day, [(LineId, LineId, Integer)], Bool, Maybe ClearingId)


clearingContent :: Clearing -> ClearingContent
clearingContent c =
    ( clearingAccount c
    , appliedOn c
    , sort [(origination a, resolution a, minor (toMoney (allocatedAmount a))) | a <- allocationList c]
    , maybe False (not . T.null) (memo c)
    , replaces c
    )


contentHasMemo :: ClearingContent -> Bool
contentHasMemo (_, _, _, hasMemo, _) = hasMemo


{- | 並行して記録された、同じ内容の消込を一つにまとめる。どの順で届いても同じになるよう、識別子の小さい方を代表にする。
まとめた識別子でも引ける。
-}
uniteClearing :: ClearingId -> Clearing -> ClearingState -> ClearingState
uniteClearing i c state = case findClearing i state of
    Nothing -> state
    Just present
        | clearingId present < clearingId c ->
            state {unitedInto = Map.insert (clearingId c) (clearingId present) united}
        | otherwise ->
            ClearingState
                (Map.insert (clearingId c) c (Map.delete (clearingId present) (clearings state)))
                (Map.insert (clearingId present) (clearingId c) (Map.map (renamed (clearingId present)) united))
    where
        united = unitedInto state
        renamed old other = if other == old then clearingId c else other
