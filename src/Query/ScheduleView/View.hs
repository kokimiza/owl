-- | 契約の予定と、対応付けた仕訳・条件の変更・相手方の予定表
module Query.ScheduleView.View
    ( ScheduleView (..)
    , MatchedEntry (..)
    , AmendmentView (..)
    , linesOf
    , matchesOf
    )
where

import Data.Map.Strict (Map)
import Data.Text (Text)
import Data.Time.Calendar (Day)

import Data.Map.Strict qualified as Map

import Domain.Contract
import Domain.Contract.CounterpartySchedule (RecordedSchedule (..))
import Domain.Contract.Progress
import Domain.Contract.Schedule
import Domain.Contract.Settlement
import Domain.Shared.Id (Id, Kind (..))


data ScheduleView = ScheduleView {
    viewContract :: Contract
    , viewCounterpartyName :: Maybe Text
    , viewTerms :: FinancingTerms
    , viewAgreedIn :: Maybe (Id 'KTx)
    , viewAmendments :: [AmendmentView]
    , viewReference :: Day
    -- ^ 次の期日と残りを数える基準の日
    , viewLines :: Either [ScheduleError] [PlannedLine]
    , viewMatches :: Map LineKey [MatchedEntry]
    -- ^ 回に対応付けた仕訳（記録した順）
    , viewStatements :: [(RecordedSchedule, Maybe (Id 'KTx))]
    -- ^ 基準の日までに作られた、相手方の予定表（取り消したものも含む）
    , viewSuperseded :: [Int]
    -- ^ 条件が変わったために相手方の予定表を使わなくなり、新しいものを受け取っていない回
    , viewPosition :: Maybe InterestPosition
    -- ^ 基準の日の終わりの、利息の見越し・繰延べ
    }
    deriving stock (Eq, Show)


-- | 回に対応付けた仕訳と、その今の姿。
data MatchedEntry = MatchedEntry {
    matchedSettlement :: Settlement
    , matchedOn :: Maybe Day
    -- ^ 会計日。捨てた下書きなら 'Nothing'
    , matchedStanding :: MatchStanding
    , matchedIn :: Maybe (Id 'KTx)
    -- ^ 対応付けを記録した Tx
    }
    deriving stock (Eq, Show)


data AmendmentView = AmendmentView {
    viewAmendment :: RecordedAmendment
    , viewAmendedIn :: Maybe (Id 'KTx)
    }
    deriving stock (Eq, Show)


linesOf :: ScheduleView -> [PlannedLine]
linesOf = either (const []) id . viewLines


matchesOf :: ScheduleView -> LineKey -> [MatchedEntry]
matchesOf view key = Map.findWithDefault [] key (viewMatches view)
