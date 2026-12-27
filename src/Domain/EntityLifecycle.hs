{- | 事業者のライフサイクルの記録（設計書 6.29）。

決算期変更・廃業・清算・継続企業の評価を、理由とともに追記のみで記録する
薄い集約。短縮事業年度そのものは Period（6.2）が重なり・連続性を検証して
作り、ここでは「変更の記録なしに作らない」（LC5）ための記録を持つ。
廃業・清算の記録後も保存義務の評価は継続する（LC6、Preservation の責務）。
継続企業の評価は法定開示の判定ではなく、結論・根拠・対応策・評価者を残す
自己評価の記録である。法人化・承継・関係当事者は
法人化が現実味を帯びてから足す。
-}
module Domain.EntityLifecycle
    ( FiscalYearChangeId
    , ClosureId
    , GoingConcernAssessmentId
    , FiscalYearChangeInput (..)
    , ClosureKind (..)
    , ClosureInput (..)
    , GoingConcernConclusion (..)
    , GoingConcernAssessmentInput (..)
    , FiscalYearChange (..)
    , Closure (..)
    , GoingConcernAssessment (..)
    , LifecycleState
    , emptyLifecycle
    , fiscalYearChangesOf
    , closuresOf
    , goingConcernAssessmentsOf
    , latestGoingConcernConclusion
    , findContradicting
    , LifecycleCommand (..)
    , LifecycleEvent (..)
    , commandOf
    , LifecycleError (..)
    , decide
    , applyEvent
    )
where

import Data.Data (Data)
import Data.List (maximumBy)
import Data.List.NonEmpty (nonEmpty)
import Data.Map.Strict (Map)
import Data.Ord (comparing)
import Data.Text (Text)
import Data.Time.Calendar (Day)
import GHC.Generics (Generic)

import Data.Map.Strict qualified as Map

import Domain.Period.FiscalYear (FiscalYearId)
import Domain.Shared.Id
import Domain.Shared.Text (isBlank)
import Domain.Shared.Validation (check, toEither)


type FiscalYearChangeId = Id 'KFiscalYearChange


type ClosureId = Id 'KClosure


type GoingConcernAssessmentId = Id 'KGoingConcernAssessment


-- | 変更後の事業年度（短縮事業年度を含む）は Period に存在するものだけを指す。
data FiscalYearChangeInput = FiscalYearChangeInput {
    changeFiscalYear :: FiscalYearId
    , changeDecidedOn :: Day
    , changeReason :: Text
    }
    deriving stock (Data, Eq, Generic, Show)


data ClosureKind
    = -- | 廃業（個人）
      BusinessClosure
    | -- | 解散（法人）
      Dissolution
    | -- | 清算結了（法人。解散の記録が前提）
      LiquidationCompleted
    deriving stock (Bounded, Data, Enum, Eq, Generic, Ord, Show)


data ClosureInput = ClosureInput {
    closureKind :: ClosureKind
    , closureEffectiveOn :: Day
    , closureReason :: Text
    }
    deriving stock (Data, Eq, Generic, Show)


data GoingConcernConclusion
    = NoMaterialUncertainty
    | MaterialUncertainty
    | GoingConcernBasisNotAppropriate
    deriving stock (Bounded, Data, Enum, Eq, Generic, Ord, Show)


data GoingConcernAssessmentInput = GoingConcernAssessmentInput {
    assessmentOn :: Day
    , assessmentPeriodLabel :: Text
    -- ^ 評価の対象期間の表示（例：2027年）
    , assessmentConclusion :: GoingConcernConclusion
    , assessmentBasis :: Text
    -- ^ 結論の根拠
    , assessmentManagementPlan :: Maybe Text
    -- ^ 対応策。重要な不確実性がある場合は必須
    , assessmentEvaluator :: Text
    }
    deriving stock (Data, Eq, Generic, Show)


data FiscalYearChange = FiscalYearChange {
    fiscalYearChangeIdOf :: FiscalYearChangeId
    , fiscalYearChangeInputOf :: FiscalYearChangeInput
    }
    deriving stock (Data, Eq, Generic, Show)


data Closure = Closure {
    closureIdOf :: ClosureId
    , closureInputOf :: ClosureInput
    }
    deriving stock (Data, Eq, Generic, Show)


data GoingConcernAssessment = GoingConcernAssessment {
    goingConcernAssessmentIdOf :: GoingConcernAssessmentId
    , goingConcernAssessmentInputOf :: GoingConcernAssessmentInput
    }
    deriving stock (Data, Eq, Generic, Show)


{- | 対象（会計年度・廃業などの種類・評価の対象期間）ごとの記録。対象どうしは、記録した順に依らない。
評価は、対象期間の中では記録した順に残す。
-}
data LifecycleState = LifecycleState {
    fiscalYearChanges :: !(Map FiscalYearId FiscalYearChange)
    , closures :: !(Map ClosureKind Closure)
    , goingConcernAssessments :: !(Map Text [GoingConcernAssessment])
    }
    deriving stock (Data, Eq, Generic, Show)


emptyLifecycle :: LifecycleState
emptyLifecycle = LifecycleState Map.empty Map.empty Map.empty


fiscalYearChangesOf :: LifecycleState -> [FiscalYearChange]
fiscalYearChangesOf = Map.elems . fiscalYearChanges


closuresOf :: LifecycleState -> [Closure]
closuresOf = Map.elems . closures


goingConcernAssessmentsOf :: LifecycleState -> [GoingConcernAssessment]
goingConcernAssessmentsOf = concat . Map.elems . goingConcernAssessments


-- | 評価した日の最も新しい結論。同じ日なら対象期間の順、同じ期間の中では後に記録したもの。
latestGoingConcernConclusion :: LifecycleState -> Maybe GoingConcernConclusion
latestGoingConcernConclusion state =
    assessmentConclusion . maximumBy (comparing recency)
        <$> nonEmpty (map goingConcernAssessmentInputOf (goingConcernAssessmentsOf state))
    where
        recency input = (assessmentOn input, assessmentPeriodLabel input)


-- | 同じ日に、違う結論を出した、ほかの対象期間。どちらを最新とするかを、日付では決められない。
findContradicting :: GoingConcernAssessmentInput -> LifecycleState -> [Text]
findContradicting input =
    filter (/= assessmentPeriodLabel input)
        . Map.keys
        . Map.filter (any (contradicts . goingConcernAssessmentInputOf))
        . goingConcernAssessments
    where
        contradicts other =
            assessmentOn other == assessmentOn input
                && assessmentConclusion other /= assessmentConclusion input


data LifecycleCommand
    = RecordFiscalYearChange FiscalYearChangeId FiscalYearChangeInput
    | RecordClosure ClosureId ClosureInput
    | RecordGoingConcernAssessment GoingConcernAssessmentId GoingConcernAssessmentInput
    deriving stock (Data, Eq, Generic, Show)


data LifecycleEvent
    = FiscalYearChangeRecorded FiscalYearChangeId FiscalYearChangeInput
    | ClosureRecorded ClosureId ClosureInput
    | GoingConcernAssessmentRecorded GoingConcernAssessmentId GoingConcernAssessmentInput
    deriving stock (Data, Eq, Generic, Show)


-- | そのイベントを生む操作。
commandOf :: LifecycleEvent -> LifecycleCommand
commandOf = \case
    FiscalYearChangeRecorded i input -> RecordFiscalYearChange i input
    ClosureRecorded i input -> RecordClosure i input
    GoingConcernAssessmentRecorded i input -> RecordGoingConcernAssessment i input


data LifecycleError
    = LifecycleRecordAlreadyExists (Id 'KGoingConcernAssessment)
    | FiscalYearChangeAlreadyExists (Id 'KFiscalYearChange)
    | ClosureRecordAlreadyExists (Id 'KClosure)
    | UnknownChangeFiscalYear FiscalYearId
    | FiscalYearChangeAlreadyRecorded FiscalYearId
    | BlankLifecycleReason
    | ClosureAlreadyRecorded ClosureKind
    | LiquidationWithoutDissolution
    | ClosureDateOutOfOrder
    | BlankAssessmentPeriod (Id 'KGoingConcernAssessment)
    | BlankAssessmentBasis (Id 'KGoingConcernAssessment)
    | BlankAssessmentEvaluator (Id 'KGoingConcernAssessment)
    | ManagementPlanRequired (Id 'KGoingConcernAssessment)
    deriving stock (Data, Eq, Generic, Show)


-- | 既存の事業年度の ID の一覧を受け取る（LC5 の存在確認のため）。
decide
    :: [FiscalYearId]
    -> LifecycleCommand
    -> LifecycleState
    -> Either [LifecycleError] [LifecycleEvent]
decide knownYears command state = case command of
    RecordFiscalYearChange i input ->
        toEither $
            [FiscalYearChangeRecorded i input]
                <$ ( check
                        (all ((/= i) . fiscalYearChangeIdOf) (fiscalYearChangesOf state))
                        (FiscalYearChangeAlreadyExists i)
                        *> check
                            (changeFiscalYear input `elem` knownYears)
                            (UnknownChangeFiscalYear (changeFiscalYear input))
                        *> check
                            (Map.notMember (changeFiscalYear input) (fiscalYearChanges state))
                            (FiscalYearChangeAlreadyRecorded (changeFiscalYear input))
                        *> check (not (isBlank (changeReason input))) BlankLifecycleReason
                   )
    RecordClosure i input ->
        toEither $
            [ClosureRecorded i input]
                <$ ( check
                        (all ((/= i) . closureIdOf) (closuresOf state))
                        (ClosureRecordAlreadyExists i)
                        *> check
                            (Map.notMember (closureKind input) (closures state))
                            (ClosureAlreadyRecorded (closureKind input))
                        *> check (not (isBlank (closureReason input))) BlankLifecycleReason
                        *> liquidationChecks input
                   )
    RecordGoingConcernAssessment i input ->
        toEither $
            [GoingConcernAssessmentRecorded i input]
                <$ ( check
                        (all ((/= i) . goingConcernAssessmentIdOf) (goingConcernAssessmentsOf state))
                        (LifecycleRecordAlreadyExists i)
                        *> check
                            (not (isBlank (assessmentPeriodLabel input)))
                            (BlankAssessmentPeriod i)
                        *> check (not (isBlank (assessmentBasis input))) (BlankAssessmentBasis i)
                        *> check
                            (not (isBlank (assessmentEvaluator input)))
                            (BlankAssessmentEvaluator i)
                        *> check
                            ( assessmentConclusion input /= MaterialUncertainty
                                || maybe False (not . isBlank) (assessmentManagementPlan input)
                            )
                            (ManagementPlanRequired i)
                   )
    where
        liquidationChecks input
            | closureKind input /= LiquidationCompleted = check True LiquidationWithoutDissolution
            | otherwise =
                case Map.lookup Dissolution (closures state) of
                    Nothing -> check False LiquidationWithoutDissolution
                    Just dissolution ->
                        check
                            ( closureEffectiveOn (closureInputOf dissolution)
                                <= closureEffectiveOn input
                            )
                            ClosureDateOutOfOrder


applyEvent :: LifecycleState -> LifecycleEvent -> LifecycleState
applyEvent state = \case
    FiscalYearChangeRecorded i input ->
        state {
            fiscalYearChanges =
                Map.insert (changeFiscalYear input) (FiscalYearChange i input) (fiscalYearChanges state)
            }
    ClosureRecorded i input ->
        state {closures = Map.insert (closureKind input) (Closure i input) (closures state)}
    GoingConcernAssessmentRecorded i input ->
        state {
            goingConcernAssessments =
                Map.insertWith
                    (flip (<>))
                    (assessmentPeriodLabel input)
                    [GoingConcernAssessment i input]
                    (goingConcernAssessments state)
            }
