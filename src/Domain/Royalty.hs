{- | ロイヤリティの変動対価の見積り・制約・報告照合（設計書 6.28）。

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
    , RoyaltyPeriod (..)
    , estimatePeriod
    , reportPeriod
    , RoyaltyState
    , emptyRoyalties
    , estimatesForContract
    , reportsForContract
    , latestEstimateFor
    , reportVariance
    , RoyaltyCommand (..)
    , RoyaltyEvent (..)
    , commandOf
    , RoyaltyError (..)
    , decide
    , applyEvent
    )
where

import Data.Data (Data)
import Data.List (unsnoc)
import Data.Map.Strict (Map)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Time.Calendar (Day)
import GHC.Generics (Generic)

import Data.Map.Strict qualified as Map

import Domain.Contract (ContractId)
import Domain.Shared.Id
import Domain.Shared.Money (Currency (..), Money (..), functionalMoney)
import Domain.Shared.Text (isBlank)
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


-- | 見積り・報告の対象：契約と期間。
data RoyaltyPeriod = RoyaltyPeriod {
    royaltyContract :: ContractId
    , royaltyFrom :: Day
    , royaltyTo :: Day
    }
    deriving stock (Data, Eq, Generic, Ord, Show)


estimatePeriod :: RoyaltyEstimateInput -> RoyaltyPeriod
estimatePeriod input = RoyaltyPeriod (estimateContract input) (estimatePeriodStart input) (estimatePeriodEnd input)


reportPeriod :: RoyaltyReportInput -> RoyaltyPeriod
reportPeriod input = RoyaltyPeriod (reportContract input) (reportPeriodStart input) (reportPeriodEnd input)


-- | 対象ごとの見積りと報告。一つの対象の中は記録した順で、対象どうしは記録した順に依らない。
data RoyaltyState = RoyaltyState {
    royaltyEstimates :: !(Map RoyaltyPeriod [RoyaltyEstimate])
    , royaltyReports :: !(Map RoyaltyPeriod [RoyaltyReport])
    }
    deriving stock (Data, Eq, Generic, Show)


emptyRoyalties :: RoyaltyState
emptyRoyalties = RoyaltyState Map.empty Map.empty


estimatesForContract :: ContractId -> RoyaltyState -> [RoyaltyEstimate]
estimatesForContract contract = ofContract contract . royaltyEstimates


reportsForContract :: ContractId -> RoyaltyState -> [RoyaltyReport]
reportsForContract contract = ofContract contract . royaltyReports


ofContract :: ContractId -> Map RoyaltyPeriod [a] -> [a]
ofContract contract = concat . Map.elems . Map.filterWithKey (\period _ -> royaltyContract period == contract)


-- | 同じ契約・同じ対象期間の最新の見積り（記録順で最後のもの）。
latestEstimateFor :: ContractId -> Day -> Day -> RoyaltyState -> Maybe RoyaltyEstimate
latestEstimateFor contract start end state =
    snd <$> (unsnoc =<< Map.lookup (RoyaltyPeriod contract start end) (royaltyEstimates state))


-- | 報告額から制約後の見積額を引いた差異。見積りがなければ分からない。
reportVariance :: RoyaltyReport -> RoyaltyState -> Maybe Money
reportVariance report state =
    fmap
        ( \estimate ->
            functionalMoney (minor (reportAmount input) - minor (effectiveEstimateAmount estimate))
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


-- | そのイベントを生む操作。
commandOf :: RoyaltyEvent -> RoyaltyCommand
commandOf = \case
    RoyaltyEstimateRecorded i input -> RecordRoyaltyEstimate i input
    RoyaltyReportRecorded i input -> RecordRoyaltyReport i input


data RoyaltyError
    = -- | 帳簿にない契約
      RoyaltyContractNotFound ContractId
    | RoyaltyRecordAlreadyExists (Id 'KRoyaltyEstimate)
    | RoyaltyReportAlreadyExists (Id 'KRoyaltyReport)
    | RoyaltyPeriodOutOfOrder (Id 'KRoyaltyEstimate)
    | ReportPeriodOutOfOrder (Id 'KRoyaltyReport)
    | InvalidRoyaltyAmount (Id 'KRoyaltyEstimate)
    | InvalidReportAmount (Id 'KRoyaltyReport)
    | ConstrainedAmountExceedsEstimate (Id 'KRoyaltyEstimate)
    | ConstraintReasonRequired (Id 'KRoyaltyEstimate)
    | BlankEstimateBasis (Id 'KRoyaltyEstimate)
    deriving stock (Data, Eq, Generic, Show)


-- | @isContract@ は、帳簿にある契約か。
decide
    :: (ContractId -> Bool) -> RoyaltyCommand -> RoyaltyState -> Either [RoyaltyError] [RoyaltyEvent]
decide isContract command state = case command of
    RecordRoyaltyEstimate i input ->
        toEither $
            [RoyaltyEstimateRecorded i input]
                <$ ( check
                        (all (all ((/= i) . royaltyEstimateIdOf)) (royaltyEstimates state))
                        (RoyaltyRecordAlreadyExists i)
                        *> known (estimateContract input)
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
                                (const (maybe False (not . isBlank) (estimateConstraintReason input)))
                                (estimateConstrainedAmount input)
                            )
                            (ConstraintReasonRequired i)
                        *> check (not (isBlank (estimateBasis input))) (BlankEstimateBasis i)
                   )
    RecordRoyaltyReport i input ->
        toEither $
            [RoyaltyReportRecorded i input]
                <$ ( check
                        (all (all ((/= i) . royaltyReportIdOf)) (royaltyReports state))
                        (RoyaltyReportAlreadyExists i)
                        *> known (reportContract input)
                        *> check
                            (reportPeriodStart input <= reportPeriodEnd input)
                            (ReportPeriodOutOfOrder i)
                        *> check
                            (validAmount (reportAmount input))
                            (InvalidReportAmount i)
                   )
    where
        known contract = check (isContract contract) (RoyaltyContractNotFound contract)
        validAmount amount = currency amount == JPY && minor amount >= 0


applyEvent :: RoyaltyState -> RoyaltyEvent -> RoyaltyState
applyEvent state = \case
    RoyaltyEstimateRecorded i input ->
        state {
            royaltyEstimates = add (estimatePeriod input) (RoyaltyEstimate i input) (royaltyEstimates state)
            }
    RoyaltyReportRecorded i input ->
        state {royaltyReports = add (reportPeriod input) (RoyaltyReport i input) (royaltyReports state)}
    where
        add period recorded = Map.insertWith (flip (<>)) period [recorded]
