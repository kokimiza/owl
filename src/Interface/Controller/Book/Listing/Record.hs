-- | 記録の一覧・詳細・確認待ち（設計書 11.2、11.3）。
module Interface.Controller.Book.Listing.Record
    ( records
    , oneRecord
    , reviewList
    , unresolvedObservations
    , matchesFor
    , knownFacts
    )
where

import Data.Bifunctor (first)
import Data.Foldable (toList)
import Data.Text (Text)
import Data.Time.Calendar (Day)

import Application.Port.Resolve.Reference
import Application.Port.Resolve.Reference.Node (resolveNodeRef)
import Domain.Book
import Domain.Book.ObservationMatch (findMatchCandidates)
import Domain.Shared.Ref (EntityRef (..))
import Infrastructure.OpenBook
import Interface.Catalog.Cli.Listing
import Interface.Cli.Listing
import Interface.Controller.Book.Listing.Common
import Interface.Presenter.Book.Listing
import Interface.Presenter.History.Diff (presentDiffError)
import Interface.Presenter.Journal.Correction (presentCorrectionTiming)
import Interface.Presenter.Traceability.Explain
import Query.CorrectionView (correctionTiming)
import Query.Diff (DiffError (DiffHistory))
import Query.Explanation (entitySummary, explainDecision, explainEntity)
import Query.History (RecordedAt (..), asRecordedAt, knowledgeAt)
import Query.RecordSearch
import Query.Traceability

import Domain.Ingestion qualified as Ingestion


-- | 条件に合う記録の一覧。
records :: Inquiry -> RecordQuery -> Either [Text] [Text]
records inquiry query = do
    accountId <- traverse (accountNamed inquiry) (queryAccount query)
    counterparty <-
        traverse (counterpartyNamed inquiry) (queryCounterparty query)
    p <- projectionOf inquiry
    pure . presentRecords lang state $
        findRecords
            ( RecordFilter
                (queryKinds query)
                (queryFrom query)
                (queryTo query)
                (queryAmount query)
                accountId
                counterparty
                (queryText query)
            )
            p
    where
        lang = inquiryLanguage inquiry
        state = inquiryState inquiry


-- | 記録の詳細と根拠。受け付ける種類（ほかの種類の識別子は拒む）を渡す。
oneRecord :: Inquiry -> [NodeKind] -> Text -> Either [Text] [Text]
oneRecord inquiry kinds wanted = do
    ref <- target
    p <- projectionOf inquiry
    explained <- case ref of
        EntityNode (RefDecision i) -> presentDecisionExplanation lang state <$> traced inquiry (explainDecision p i)
        _ -> presentEntityExplanation lang state <$> traced inquiry (explainEntity p ref)
    timing <- correctionOf p ref
    pure (presentRecord lang (inquiryDay inquiry) state ref (timing <> explained))
    where
        lang = inquiryLanguage inquiry
        book = inquiryBook inquiry
        state = inquiryState inquiry

        -- 訂正の区別は、その仕訳を記録した時点の締めの状態で決まる（後の締めや再開で変えない）
        correctionOf p = \case
            EntityNode (RefJournal i)
                | Just tx <- summaryRecordedIn =<< nodeSummary p (EntityNode (RefJournal i)) -> do
                    past <-
                        first
                            (pure . presentDiffError lang (inquiryTransactions inquiry) . DiffHistory)
                            (asRecordedAt (AtTransaction (txRefId tx)) (openedTxHistory book))
                    Right (map (presentCorrectionTiming lang past) (toList (correctionTiming past i)))
            _ -> Right []

        -- 受け付ける種類の記録だけを返す
        target = do
            ref <-
                named
                    inquiry
                    ( if kinds == [AccountNode]
                        then EntityNode . RefAccount <$> resolveAccountAny state wanted
                        else resolveNodeRef state wanted
                    )
            if nodeKindOf ref `elem` kinds then Right ref else failing inquiry WrongKind


-- | 確認を待つ記録と、その要約。
reviewList :: Inquiry -> Either [Text] [Text]
reviewList inquiry = do
    p <- projectionOf inquiry
    rows <-
        traverse
            (\(reason, ref) -> (reason,) . entitySummary <$> traced inquiry (explainEntity p ref))
            (reviewItems state)
    Right (presentReview lang state rows)
    where
        lang = inquiryLanguage inquiry
        state = inquiryState inquiry


-- | まだ何の事実か決めていない明細。
unresolvedObservations :: Inquiry -> [Text]
unresolvedObservations inquiry =
    presentObservations lang state (Ingestion.findUnresolvedObservations (bookIngestion state))
    where
        lang = inquiryLanguage inquiry
        state = inquiryState inquiry


-- | 明細の照合候補。
matchesFor :: Inquiry -> Text -> Either [Text] [Text]
matchesFor inquiry wanted = do
    i <- named inquiry (resolveObservation (bookIngestion state) wanted)
    Right (presentMatches lang state (findMatchCandidates state i))
    where
        lang = inquiryLanguage inquiry
        state = inquiryState inquiry


-- | ある日に知っていたと申告された事実（設計書 6.14.3）。
knownFacts :: Inquiry -> Day -> [Text]
knownFacts inquiry day =
    presentKnownFacts lang state day (knowledgeAt day state)
    where
        lang = inquiryLanguage inquiry
        state = inquiryState inquiry
