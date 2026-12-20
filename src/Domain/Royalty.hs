{- | ロイヤリティの変動対価の見積り・制約・報告照合（設計書 6.28、T20-01）。

見積りは上書きせず、変更は新しい見積りとして追加する（PD5）。制約後の
金額と根拠、ライセンシーの報告額との差異を追跡できる記録だけを持ち、
収益認識の仕訳生成は扱わない（収益が発生した時点で、適用する会計基準を
一次資料で裏取りしてから足す）。
-}
module Domain.Royalty
    ( RoyaltyEstimateId
    , RoyaltyReportId
    , EstimateMethod (..)
    , RoyaltyEstimateInput (..)
    , RoyaltyReportInput (..)
    , RoyaltyEstimate (..)
    , RoyaltyReport (..)
    , effectiveEstimateAmount
    , RoyaltyState
    , emptyRoyalties
    , estimatesForContract
    , reportsForContract
    , latestEstimateFor
    , reportVariance
    , RoyaltyCommand (..)
    , RoyaltyEvent (..)
    , RoyaltyError (..)
    , decide
    , applyEvent
    )
where

import Data.Data (Data)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Time.Calendar (Day)
import GHC.Generics (Generic)

import Data.Text qualified as T

import Domain.Contract (ContractId)
import Domain.Shared.Id
import Domain.Shared.Money (Currency (..), Money (..))
import Domain.Shared.Validation (check, toEither)


type RoyaltyEstimateId = Id 'KRoyaltyEstimate


type RoyaltyReportId = Id 'KRoyaltyReport


-- | 変動対価の見積り方法。
data EstimateMethod
    = ExpectedValue
    | MostLikelyAmount
    deriving stock (Bounded, Data, Enum, Eq, Generic, Ord, Show)


data RoyaltyEstimateInput = RoyaltyEstimateInput {
    estimateContract :: ContractId
    , estimatePeriodStart :: Day
    , estimatePeriodEnd :: Day
    , estimateMethod :: EstimateMethod
    , estimateAmount :: Money
    , estimateConstrainedAmount :: Maybe Money
    -- ^ 制約後の金額。制約を掛けない場合は 'Nothing'
    , estimateConstraintReason :: Maybe Text
    -- ^ 制約の根拠。制約後の金額がある場合は必須
    , estimateBasis :: Text
    -- ^ 見積りの根拠（料率・販売見込み等）
    , estimateRecordedOn :: Day
    }
    deriving stock (Data, Eq, Generic, Show)


data RoyaltyReportInput = RoyaltyReportInput {
    reportContract :: ContractId
    , reportPeriodStart :: Day
    , reportPeriodEnd :: Day
    , reportAmount :: Money
    , reportReportedOn :: Day
    , reportNote :: Text
    }
    deriving stock (Data, Eq, Generic, Show)


data RoyaltyEstimate = RoyaltyEstimate {
    royaltyEstimateIdOf :: RoyaltyEstimateId
    , royaltyEstimateInputOf :: RoyaltyEstimateInput
    }
    deriving stock (Data, Eq, Generic, Show)


data RoyaltyReport = RoyaltyReport {
    royaltyReportIdOf :: RoyaltyReportId
    , royaltyReportInputOf :: RoyaltyReportInput
    }
    deriving stock (Data, Eq, Generic, Show)


-- | 制約後の金額。制約がなければ見積額そのもの。
effectiveEstimateAmount :: RoyaltyEstimate -> Money
effectiveEstimateAmount estimate =
    fromMaybe
        (estimateAmount input)
        (estimateConstrainedAmount input)
    where
        input = royaltyEstimateInputOf estimate


data RoyaltyState = RoyaltyState {
    royaltyEstimates :: [RoyaltyEstimate]
    , royaltyReports :: [RoyaltyReport]
    }
    deriving stock (Data, Eq, Generic, Show)


emptyRoyalties :: RoyaltyState
emptyRoyalties = RoyaltyState [] []


estimatesForContract :: ContractId -> RoyaltyState -> [RoyaltyEstimate]
estimatesForContract contract state =
    filter ((== contract) . estimateContract . royaltyEstimateInputOf) (royaltyEstimates state)


reportsForContract :: ContractId -> RoyaltyState -> [RoyaltyReport]
reportsForContract contract state =
    filter ((== contract) . reportContract . royaltyReportInputOf) (royaltyReports state)


-- | 同じ契約・同じ対象期間の最新の見積り（記録順で最後のもの）。
latestEstimateFor :: ContractId -> Day -> Day -> RoyaltyState -> Maybe RoyaltyEstimate
latestEstimateFor contract start end state =
    case filter matches (estimatesForContract contract state) of
        [] -> Nothing
        matches' -> Just (last matches')
    where
        matches estimate =
            estimatePeriodStart input == start && estimatePeriodEnd input == end
            where
                input = royaltyEstimateInputOf estimate


-- | 報告額から制約後の見積額を引いた差異。見積りがなければ分からない。
reportVariance :: RoyaltyReport -> RoyaltyState -> Maybe Money
reportVariance report state =
    fmap
        ( \estimate ->
            Money JPY (minor (reportAmount input) - minor (effectiveEstimateAmount estimate))
        )
        (latestEstimateFor (reportContract input) (reportPeriodStart input) (reportPeriodEnd input) state)
    where
        input = royaltyReportInputOf report


data RoyaltyCommand
    = RecordRoyaltyEstimate RoyaltyEstimateId RoyaltyEstimateInput
    | RecordRoyaltyReport RoyaltyReportId RoyaltyReportInput
    deriving stock (Data, Eq, Generic, Show)


data RoyaltyEvent
    = RoyaltyEstimateRecorded RoyaltyEstimateId RoyaltyEstimateInput
    | RoyaltyReportRecorded RoyaltyReportId RoyaltyReportInput
    deriving stock (Data, Eq, Generic, Show)


data RoyaltyError
    = RoyaltyRecordAlreadyExists (Id 'KRoyaltyEstimate)
    | RoyaltyReportAlreadyExists (Id 'KRoyaltyReport)
    | RoyaltyPeriodOutOfOrder (Id 'KRoyaltyEstimate)
    | ReportPeriodOutOfOrder (Id 'KRoyaltyReport)
    | InvalidRoyaltyAmount (Id 'KRoyaltyEstimate)
    | InvalidReportAmount (Id 'KRoyaltyReport)
    | ConstrainedAmountExceedsEstimate (Id 'KRoyaltyEstimate)
    | ConstraintReasonRequired (Id 'KRoyaltyEstimate)
    | BlankEstimateBasis (Id 'KRoyaltyEstimate)
    deriving stock (Data, Eq, Generic, Show)


decide :: RoyaltyCommand -> RoyaltyState -> Either [RoyaltyError] [RoyaltyEvent]
decide command state = case command of
    RecordRoyaltyEstimate i input ->
        toEither $
            [RoyaltyEstimateRecorded i input]
                <$ ( check
                        (all ((/= i) . royaltyEstimateIdOf) (royaltyEstimates state))
                        (RoyaltyRecordAlreadyExists i)
                        *> check
                            (estimatePeriodStart input <= estimatePeriodEnd input)
                            (RoyaltyPeriodOutOfOrder i)
                        *> check
                            (validAmount (estimateAmount input))
                            (InvalidRoyaltyAmount i)
                        *> check
                            (maybe True validAmount (estimateConstrainedAmount input))
                            (InvalidRoyaltyAmount i)
                        *> check
                            ( maybe
                                True
                                (\constrained -> minor constrained <= minor (estimateAmount input))
                                (estimateConstrainedAmount input)
                            )
                            (ConstrainedAmountExceedsEstimate i)
                        *> check
                            ( maybe
                                True
                                (const (maybe False (not . blank) (estimateConstraintReason input)))
                                (estimateConstrainedAmount input)
                            )
                            (ConstraintReasonRequired i)
                        *> check (not (blank (estimateBasis input))) (BlankEstimateBasis i)
                   )
    RecordRoyaltyReport i input ->
        toEither $
            [RoyaltyReportRecorded i input]
                <$ ( check
                        (all ((/= i) . royaltyReportIdOf) (royaltyReports state))
                        (RoyaltyReportAlreadyExists i)
                        *> check
                            (reportPeriodStart input <= reportPeriodEnd input)
                            (ReportPeriodOutOfOrder i)
                        *> check
                            (validAmount (reportAmount input))
                            (InvalidReportAmount i)
                   )
    where
        blank = T.null . T.strip
        validAmount amount = currency amount == JPY && minor amount >= 0


applyEvent :: RoyaltyState -> RoyaltyEvent -> RoyaltyState
applyEvent state = \case
    RoyaltyEstimateRecorded i input ->
        state {royaltyEstimates = royaltyEstimates state <> [RoyaltyEstimate i input]}
    RoyaltyReportRecorded i input ->
        state {royaltyReports = royaltyReports state <> [RoyaltyReport i input]}
