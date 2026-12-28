-- | 保存期間の計算し直しと、削除してよいかの判断（設計書 6.20.6、FR-RET-004）。
module Domain.Preservation.RetentionService
    ( BooksRetention (..)
    , ReleaseBlocker (..)
    , releaseBlockers
    , runningObligations
    , booksRetention
    , recalculate
    , computeRetention
    )
where

import Data.Data (Data)
import Data.Maybe (fromMaybe)
import Data.Time.Calendar (Day)
import GHC.Generics (Generic)

import Domain.LegalRule (LegalRuleRef)
import Domain.Preservation.Classification
import Domain.Preservation.Context
import Domain.Preservation.Error
import Domain.Preservation.Obligation
import Domain.Preservation.Retention
import Domain.Preservation.State
import Domain.Shared.Id
import Domain.Shared.Reason (Reason)
import Domain.Taxpayer (PeriodProfile (..), TaxPeriodId)


-- | ある日の属する課税期間について計算した、帳簿の保存期間の状態。
data BooksRetention
    = -- | 期限（この日まで保存する）
      BooksRetainedUntil Day
    | -- | 課税期間の属性・規則がないなどで計算できない
      BooksRetentionUnknown
    | BooksReleased [LegalRuleRef]
    deriving stock (Data, Eq, Generic, Show)


-- | 削除（例外的な削除・所在の削除）を妨げる理由。空なら削除できる（6.20.6 canRelease）。
data ReleaseBlocker
    = NotClassified
    | NoObligationEstablished
    | ObligationStillActive ObligationId RetentionStatus
    deriving stock (Data, Eq, Generic, Show)


{- | 削除できるかを評価し直す（6.20.6）。現在の属性と規則で計算し直して期限内・要確認の保存義務がある、
保存区分が未分類、法定の区分なのに保存義務がない、のいずれかなら削除できない。

保存区分によらず保存義務を見る。義務を設けた後に、法定保存の対象外へ分類し直しても、義務は終わらない。
-}
releaseBlockers
    :: PreservationContext -> Day -> Id 'KEvidence -> PreservationState -> [ReleaseBlocker]
releaseBlockers context today e state = case classifiedProfile <$> findClassification e state of
    Nothing -> NotClassified : running
    Just PendingClassification -> NotClassified : running
    Just NonStatutoryReference -> running
    Just _
        | null (findObligationsOf e state) -> [NoObligationEstablished]
        | otherwise -> running
    where
        running = map (uncurry ObligationStillActive) (runningObligations context today e state)


{- | @today@ に、現在の属性と規則で計算し直して、期限を過ぎたと言えない保存義務。計算できないものは要確認として含める。

解除した義務も計算し直す。解除は、そのときの属性で期限を過ぎていたという記録で、後の訂正で期限が延びることがある。
-}
runningObligations
    :: PreservationContext
    -> Day
    -> Id 'KEvidence
    -> PreservationState
    -> [(ObligationId, RetentionStatus)]
runningObligations context today e state =
    [ (obligationId o, status)
    | o <- findObligationsOf e state
    , let
        status = currentStatus o
    , not (isExpired status)
    ]
    where
        currentStatus o = case recalculate context o of
            Right record -> retentionStatus today (recordedResult record)
            Left _ -> RetentionNeedsReview []


{- | 帳簿の記載事項を消せるかを評価する：@today@ に、@content@ の日の属する課税期間の帳簿（仕訳帳など）の保存期間が
過ぎているか。仕入税額控除・欠損金の有無は、期間が最も長くなる場合（あり）として計算する。属性・規則がない、
要確認の条件があるなど、計算できないときは 'BooksRetentionUnknown'（消せない）。
-}
booksRetention :: PreservationContext -> Day -> Day -> BooksRetention
booksRetention context today content = fromMaybe BooksRetentionUnknown do
    profile <- profileOn context content
    record <-
        either
            (const Nothing)
            Just
            ( computeRetention
                context
                (profilePeriod profile)
                (ObligationInput StatutoryBooks (Just content) (Just True) (Just True))
                Nothing
            )
    pure case retentionStatus today (recordedResult record) of
        Expired _ -> BooksReleased (retentionRefs (recordedResult record))
        Retaining until' -> BooksRetainedUntil until'
        RetentionNeedsReview _ -> BooksRetentionUnknown


-- | 課税期間の現在の属性と、その規則の組で保存期間を計算し直す。
recalculate
    :: PreservationContext -> PreservationObligation -> Either [PreservationError] RetentionRecord
recalculate context o = computeRetention context (obligationPeriod o) (obligationInput o) Nothing


computeRetention
    :: PreservationContext
    -> TaxPeriodId
    -> ObligationInput
    -> Maybe Reason
    -> Either [PreservationError] RetentionRecord
computeRetention context period input reason = do
    profile <- requireProfile context period
    set <- requireRuleSet context (profileRules profile)
    year <- maybe (Left [BusinessYearNotFound period]) Right (businessYearOf context profile)
    pure (calculateWith set (profileRules profile) (retentionInputFor profile year input) reason)
