-- | 仕訳明細・期首の取崩し・消込の入力（Port）。
module Application.Port.Resolve.Input.Journal
    ( LineRequest (..)
    , resolveLineInput
    , ReverseOnRequest (..)
    , resolveReversalPlan
    , JournalRequest (..)
    , resolveJournalTarget
    , AllocationRequest (..)
    , ClearingRequest (..)
    , resolveClearingInput
    )
where

import Data.Text (Text)
import Data.Time.Calendar (Day)

import Application.Port.Resolve.Error
import Application.Port.Resolve.Input.Classification (TagRequest, resolveLineTags)
import Application.Port.Resolve.Reference (resolveCounterparty, resolveLine, resolveResource)
import Application.Port.Resolve.Value (resolveAccount, resolveAmount, resolveSubaccount)
import Domain.Book (BookState, bookAssets, bookChart, bookCounterparties, bookLedger, bookYears)
import Domain.Book.Account (Side)
import Domain.Clearing (AllocationInput (..), ClearingInput (..))
import Domain.Decision (JournalTarget (..), Outcome (..), entriesToReverse)
import Domain.Ledger.Journal (EntryId, EntryKind (..), LineInput (..), ReversalPlan (..))
import Domain.Period.FiscalYear (findNextPeriodStart, findNextYearStart)


-- | 仕訳明細。科目はコードで、資源（固定資産）は短縮 ID（@AST-@）で指定する。
data LineRequest = LineRequest {
    lrAccount :: Text
    , lrSide :: Side
    , lrAmount :: Integer
    , lrCounterparty :: Maybe Text
    -- ^ 取引先の短縮 ID（@CP-@）
    , lrDueDate :: Maybe Day
    , lrMemo :: Maybe Text
    , lrResource :: Maybe Text
    -- ^ 資産計上・償却・処分の明細が対象とする資源
    , lrSubaccount :: Maybe Text
    -- ^ 補助科目。勘定科目の中のコードで指定する
    , lrTags :: [TagRequest]
    -- ^ 拠点・部門・分析軸への割当
    }
    deriving stock (Eq, Show)


resolveLineInput :: BookState -> LineRequest -> Resolving LineInput
resolveLineInput state request =
    ( \(account, subaccount) money party resource tags ->
        LineInput {
            liAccount = account
            , liSubaccount = subaccount
            , liSide = lrSide request
            , liAmount = money
            , liCounterparty = party
            , liDueDate = lrDueDate request
            , liMemo = lrMemo request
            , liResource = resource
            , liTags = tags
            }
    )
        <$> resolved accountOf
        <*> resolved (resolveAmount (lrAmount request))
        <*> traverse (resolved . resolveCounterparty (bookCounterparties state)) (lrCounterparty request)
        <*> traverse (resolved . resolveResource (bookAssets state)) (lrResource request)
        <*> resolveLineTags state (lrTags request)
    where
        chart = bookChart state
        accountOf = do
            account <- resolveAccount chart (lrAccount request)
            (account,) <$> traverse (resolveSubaccount chart account (lrAccount request)) (lrSubaccount request)


-- | 期首の取崩しの日。翌年度・翌期間の最初の日か、日付で指定する。
data ReverseOnRequest = ReverseNextYear | ReverseNextPeriod | ReverseOnDay Day
    deriving stock (Eq, Show)


resolveReversalPlan :: BookState -> Day -> Maybe ReverseOnRequest -> Resolving (Maybe ReversalPlan)
resolveReversalPlan state on = traverse \request ->
    ReversalPlan <$> case request of
        ReverseNextYear -> following findNextYearStart
        ReverseNextPeriod -> following findNextPeriodStart
        ReverseOnDay day -> pure day
    where
        following find = resolved (maybe (Left [DayWithoutFiscalYear on]) Right (find on (bookYears state)))


-- | 判断の確定時に作る仕訳。通常の仕訳として作り、@jrPost@ なら同じ Tx で確定する。
data JournalRequest = JournalRequest {
    jrDescription :: Text
    , jrPost :: Bool
    , jrReverseOn :: Maybe ReverseOnRequest
    }
    deriving stock (Eq, Show)


{- | 判断の確定時に作る仕訳の指定。訂正なら、取り消すグループの各仕訳に @spare@ から反対仕訳の識別子を割り当てる。
グループが要求の後に変わっていれば、ドメインが拒否する。
-}
resolveJournalTarget
    :: BookState -> Outcome -> Day -> EntryId -> [EntryId] -> JournalRequest -> Resolving JournalTarget
resolveJournalTarget state outcome on entry spare request =
    JournalTarget
        entry
        Regular
        (jrDescription request)
        (jrPost request)
        Nothing
        (zipWith const spare (entriesToReverse outcome (bookLedger state)))
        <$> resolveReversalPlan state on (jrReverseOn request)


-- | 消込の配分。発生側と決済側の仕訳明細を @JE-xxxxxxxx/n@ の形で指定する。
data AllocationRequest = AllocationRequest {
    arOrigination :: Text
    , arResolution :: Text
    , arAmount :: Integer
    }
    deriving stock (Eq, Show)


-- | 消込の内容（記録と訂正で共有する）。科目はコードで指定する。
data ClearingRequest = ClearingRequest {
    crAccount :: Text
    , crDate :: Day
    , crAllocations :: [AllocationRequest]
    , crMemo :: Maybe Text
    }
    deriving stock (Eq, Show)


resolveClearingInput :: BookState -> ClearingRequest -> Resolving ClearingInput
resolveClearingInput state request =
    ( \account allocations ->
        ClearingInput {
            ciAccount = account
            , ciAppliedOn = crDate request
            , ciAllocations = allocations
            , ciMemo = crMemo request
            }
    )
        <$> resolved (resolveAccount (bookChart state) (crAccount request))
        <*> traverse allocation (crAllocations request)
    where
        allocation a =
            AllocationInput
                <$> resolved (resolveLine (bookLedger state) (arOrigination a))
                <*> resolved (resolveLine (bookLedger state) (arResolution a))
                <*> resolved (resolveAmount (arAmount a))
