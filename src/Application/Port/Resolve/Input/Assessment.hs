-- | 誤謬と重要性の評価の入力（Port）。
module Application.Port.Resolve.Input.Assessment
    ( AnswerRequest (..)
    , MeasureRequest (..)
    , AssessmentContentRequest (..)
    , AssessmentRequest (..)
    , resolveAssessmentInput
    )
where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Data.Time.Calendar (Day)

import Application.Port.Resolve.Error
import Application.Port.Resolve.Reference (resolveAssessment, resolveSubject)
import Application.Port.Resolve.Value (resolveReason)
import Domain.Assessment
    ( Answer (..)
    , AssessmentInput (..)
    , ContentInput (..)
    , ErrorConclusion
    , Materiality
    , Measure (..)
    , QualitativeFactor
    )
import Domain.Book (BookState, bookAssessments)
import Domain.Fact (KnowledgeInput)
import Domain.Policy (StandardRef)
import Domain.Shared.Actor (Actor)
import Domain.Shared.Money (functionalMoney)


-- | 評価の 3 つの問いへの回答と、その説明（E4）。
data AnswerRequest = YesBecause Text | NoBecause Text | UndeterminedBecause Text
    deriving stock (Eq, Show)


-- | 定量的な要素。金額は機能通貨の整数で、誤謬の金額は負でもよい。
data MeasureRequest = MeasureRequest {
    mrName :: Text
    , mrMisstatement :: Integer
    , mrBenchmarkName :: Text
    , mrBenchmark :: Integer
    }
    deriving stock (Eq, Show)


{- | 評価の内容。誤謬の評価は対象の記録（@JE-@・@DEC-@・@EVT-@）と知った日（省略時は記録日）を、
重要性の判断は対象と併せて評価した誤謬の評価（@ASM-@）を指定する。
-}
data AssessmentContentRequest
    = ErrorRequest (NonEmpty Text) (Maybe Day) AnswerRequest AnswerRequest AnswerRequest ErrorConclusion
    | MaterialityRequest (NonEmpty Text) [Text] [MeasureRequest] [QualitativeFactor] Materiality
    deriving stock (Eq, Show)


data AssessmentRequest = AssessmentRequest {
    asContent :: AssessmentContentRequest
    , asReason :: Text
    , asStandards :: [StandardRef]
    }
    deriving stock (Eq, Show)


-- | 判断者・判断日と、知った日の既定値は、リクエストではなく実行の文脈から与える。
resolveAssessmentInput
    :: BookState
    -> Actor
    -> Day
    -> (Maybe Day -> KnowledgeInput)
    -> AssessmentRequest
    -> Resolving AssessmentInput
resolveAssessmentInput state actor decidedOn knowledge request =
    (\content reason -> AssessmentInput content reason (asStandards request) actor decidedOn)
        <$> contentOf (asContent request)
        <*> resolved (resolveReason "reason" (asReason request))
    where
        contentOf = \case
            ErrorRequest subjects knownOn existed obtainable reasonable conclusion ->
                (\refs a b c -> ErrorInput refs (knowledge knownOn) a b c conclusion)
                    <$> traverse (resolved . resolveSubject state) subjects
                    <*> answer "information existed" existed
                    <*> answer "reasonably obtainable" obtainable
                    <*> answer "original judgement reasonable" reasonable
            MaterialityRequest targets others measures factors conclusion ->
                (\ts os -> MaterialityInput ts os (map measure measures) factors conclusion)
                    <$> traverse assessment targets
                    <*> traverse assessment others
        assessment = resolved . resolveAssessment (bookAssessments state)
        answer field = \case
            YesBecause text -> Yes <$> resolved (resolveReason field text)
            NoBecause text -> No <$> resolved (resolveReason field text)
            UndeterminedBecause text -> Undetermined <$> resolved (resolveReason field text)
        measure (MeasureRequest name amount benchmarkName benchmark) =
            Measure name (functionalMoney amount) benchmarkName (functionalMoney benchmark)
