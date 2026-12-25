-- | 事実・判断・評価・下書きの仕訳。
module Support.AppFixtures.Decision
    ( purchaseContent
    , recordedFact
    , capitalize
    , proposed
    , errorAssessment
    , proposedAssessment
    , confirmedAssessment
    , draftRequest
    , drafted
    , withFact
    )
where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Data.Time.Calendar (fromGregorian)
import Data.Word (Word64)

import Application.Command.Assessment.ConfirmAssessment (confirmAssessment)
import Application.Command.Assessment.ProposeAssessment (proposeAssessment)
import Application.Command.Decision.ProposeDecision (proposeDecision)
import Application.Command.Env
import Application.Command.Fact.RecordFact (recordFact)
import Application.Command.Journal.CreateDraftJournal (createDraftJournal)
import Application.Port.Assessment.ConfirmAssessment (ConfirmAssessmentRequest (..))
import Application.Port.Assessment.ProposeAssessment
    ( ProposeAssessmentRequest (..)
    , ProposeAssessmentResponse (..)
    )
import Application.Port.Decision.ProposeDecision
import Application.Port.Fact.RecordFact
import Application.Port.Journal.CreateDraftJournal
import Application.Port.Resolve.Input
import Application.Port.Resolve.Reference
import Domain.Assessment (AssessmentId, ErrorConclusion (..))
import Domain.Book (BookState, bookAssessments, bookDecisions, bookFacts, bookIngestion, bookLedger)
import Domain.Book.Account (Side (..))
import Domain.Decision (DecisionId, DecisionKind (..))
import Domain.Fact (FactDates (..), FactId, FactKind (..), InitialFactStatus (..))
import Domain.Ledger.Journal (EntryId, EntryKind (..))
import Domain.Policy (StandardRef (IAS8), Treatment (..))
import Support.AppFixtures.Book
import Support.AppFixtures.Env
import Support.AppFixtures.Statement
import Support.AppFixtures.Transaction


-- | 機材 100,000 円の購入という経済的事実の内容。
purchaseContent :: FactContentRequest
purchaseContent =
    FactContentRequest {
        fcKind = Purchase
        , fcDates = FactDates (fromGregorian 2027 2 10) Nothing Nothing Nothing Nothing
        , fcDescription = "機材の購入"
        , fcCounterparty = Nothing
        , fcAmount = 100000
        , fcItems = []
        , fcContract = Nothing
        }


-- | 経済的事実だけを手入力で記録する。後の記録と短縮 ID が衝突し得るので、正式な ID で返す。
recordedFact :: Word64 -> InitialFactStatus -> BookState -> IO (BookState, FactId)
recordedFact seed status s = do
    c <-
        expectCommitted
            (recordFact (envOn seed) s (RecordFactRequest Nothing purchaseContent status "請求書に基づき手入力"))
    i <-
        expectResolved
            (resolveFact (bookFacts (committedState c)) (responseRecordedFact (committedResponse c)))
    pure (committedState c, i)


-- | 事実を資産計上する判断（機材 / 未払金）。
capitalize :: Text -> DecisionRequest
capitalize fact =
    DecisionRequest {
        drSubjects = fact :| []
        , drKind = Recognition
        , drTreatment = CapitalizePPE
        , drOutcome =
            PostLines
                ( LineRequest "1111" Debit 100000 Nothing Nothing Nothing Nothing Nothing []
                    :| [LineRequest "2012" Credit 100000 Nothing Nothing Nothing Nothing Nothing []]
                )
        , drReason = Just "事業用の機材として資産計上"
        , drBasisFacts = []
        , drEffectiveOn = fromGregorian 2027 2 10
        , drManual = False
        , drChange = Nothing
        , drPeriodEffects = []
        , drImpracticable = Nothing
        }


-- | 確定済みの事実に対する、資産計上の判断の提案。
proposed :: IO (BookState, FactId, DecisionId)
proposed = do
    (s, fact) <- recordedFact 2 AsConfirmed =<< bookCreated
    c <-
        expectCommitted
            (proposeDecision (envOn 3) s (ProposeDecisionRequest (capitalize (displayFactIn (bookFacts s) fact))))
    d <-
        expectResolved
            (resolveDecision (bookDecisions (committedState c)) (responseProposedDecision (committedResponse c)))
    pure (committedState c, fact, d)


-- | 仕訳の誤りについての当期の誤謬の評価（報告版はまだない）。
errorAssessment :: Text -> AssessmentRequest
errorAssessment subject =
    AssessmentRequest
        ( ErrorRequest
            (subject :| [])
            Nothing
            (YesBecause "請求書は記帳時に手元にあった")
            (YesBecause "請求書の金額を確認できた")
            (NoBecause "転記の誤り")
            CurrentPeriodError
        )
        "請求書と仕訳の金額が違う"
        [IAS8]


-- | 購入の仕訳についての誤謬の評価の提案。
proposedAssessment :: IO (BookState, AssessmentId)
proposedAssessment = do
    sc <- scenario
    c <-
        expectCommitted
            ( proposeAssessment
                (envOn 4)
                (scState sc)
                (ProposeAssessmentRequest (errorAssessment (scPurchase sc)))
            )
    i <-
        expectResolved
            ( resolveAssessment
                (bookAssessments (committedState c))
                (responseProposedAssessment (committedResponse c))
            )
    pure (committedState c, i)


-- | 確定した誤謬の評価。
confirmedAssessment :: IO (BookState, AssessmentId)
confirmedAssessment = do
    (s, i) <- proposedAssessment
    c <-
        expectCommitted
            (confirmAssessment (envOn 5) s (ConfirmAssessmentRequest (displayAssessmentIn (bookAssessments s) i)))
    pure (committedState c, i)


-- | 消耗品 3,000 円を現金で支払った手入力の仕訳下書き。
draftRequest :: CreateDraftJournalRequest
draftRequest =
    CreateDraftJournalRequest {
        cjKind = Regular
        , cjDate = fromGregorian 2027 2 15
        , cjDescription = "消耗品の購入"
        , cjLines =
            [ LineRequest "5110" Debit 3000 Nothing Nothing Nothing Nothing Nothing []
            , LineRequest "1011" Credit 3000 Nothing Nothing Nothing Nothing Nothing []
            ]
        , cjReason = "レシートに基づき手入力"
        , cjReverseOn = Nothing
        }


-- | 手入力の仕訳下書きを作った帳簿と、その仕訳の正式な ID。
drafted :: IO (BookState, EntryId)
drafted = do
    s <- bookCreated
    c <- expectCommitted (createDraftJournal (envOn 2) s draftRequest)
    e <-
        expectResolved
            (resolveEntry (bookLedger (committedState c)) (responseDraftEntry (committedResponse c)))
    pure (committedState c, e)


-- | 取り込んだ観測情報と、手入力の確定済みの事実。参照は最終状態での表示形式。
withFact :: IO (BookState, [Text], Text)
withFact = do
    (s, observations) <- imported
    (later, fact) <- recordedFact 4 AsConfirmed s
    pure
        ( later
        , map (displayObservationIn (bookIngestion later)) observations
        , displayFactIn (bookFacts later) fact
        )
