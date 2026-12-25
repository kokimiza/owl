-- | 固定資産と、締めの承認。
module Support.AppFixtures.Asset
    ( AssetScenario (..)
    , resourceRequest
    , valuationRequest
    , registered
    , valued
    , closedWithAcks
    )
where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Data.Time.Calendar (fromGregorian)

import Application.Command.Asset.EstablishValuation (establishValuation)
import Application.Command.Asset.RegisterResource (registerResource)
import Application.Command.Decision.RecordDecision (recordDecision)
import Application.Command.Env
import Application.Command.Error (AppError (..))
import Application.Port.Asset.EstablishValuation
import Application.Port.Asset.RegisterResource
import Application.Port.Decision.RecordDecision
import Application.Port.Resolve.Input
import Application.Port.Resolve.Reference
import Domain.Asset (ResourceId)
import Domain.Book (BookError (..), BookState, bookAssets, bookDecisions, bookFacts)
import Domain.Book.Account (Side (..))
import Domain.Closing (ClosingError (..))
import Domain.Fact (FactId, InitialFactStatus (..))
import Domain.Shared.Check (checkId)
import Support.AppFixtures.Book
import Support.AppFixtures.Decision
import Support.AppFixtures.Env


-- | 購入の事実から機材を資源として登録し（2027-02-10 から使用）、その資源を明細に示した資産計上の判断に基づいて評価を始めた帳簿。
data AssetScenario = AssetScenario {
    asState :: BookState
    , asResource :: ResourceId
    , asPurchaseFact :: FactId
    }


resourceRequest :: Text -> RegisterResourceRequest
resourceRequest fact =
    RegisterResourceRequest {
        rgName = "撮影機材"
        , rgAcquiredOn = fromGregorian 2027 2 10
        , rgAvailableOn = Just (fromGregorian 2027 2 10)
        , rgSerialNumber = Just "SN-001"
        , rgFacts = [fact]
        }


valuationRequest :: Text -> Text -> EstablishValuationRequest
valuationRequest resource decision =
    EstablishValuationRequest {
        evResource = resource
        , evRecognition = decision
        , evAssetAccount = "1111"
        , evAccumulatedAccount = "1119"
        , evExpenseAccount = "5111"
        , evCost = 100000
        , evEstimate = EstimateRequest 60 0
        , evReason = "取得原価で計上し、5 年の定額法で償却"
        }


-- | 購入の事実・資源の登録・資産計上の判断（確定済みの仕訳）までの帳簿（評価は未開始）。envOn 2〜4 を使う。
registered :: IO (BookState, ResourceId, FactId, Text)
registered = do
    (bought, fact) <- recordedFact 2 AsConfirmed =<< bookCreated
    let
        factRef = displayFactIn (bookFacts bought) fact
    r <- expectCommitted (registerResource (envOn 3) bought (resourceRequest factRef))
    let
        withResource = committedState r
    resource <-
        expectResolved (resolveResource (bookAssets withResource) (responseResource (committedResponse r)))
    let
        resourceRef = displayResourceIn (bookAssets withResource) resource
        capitalization =
            (capitalize (displayFactIn (bookFacts withResource) fact)) {
                drOutcome =
                    PostLines
                        ( LineRequest "1111" Debit 100000 Nothing Nothing Nothing (Just resourceRef) Nothing []
                            :| [LineRequest "2012" Credit 100000 Nothing Nothing Nothing Nothing Nothing []]
                        )
                }
    d <-
        expectCommitted
            ( recordDecision
                (envOn 4)
                withResource
                (RecordDecisionRequest capitalization (Just (JournalRequest "機材の購入" True Nothing)))
            )
    let
        after = committedState d
    decision <-
        expectResolved
            (resolveDecision (bookDecisions after) (responseRecordedDecision (committedResponse d)))
    pure (after, resource, fact, displayDecisionIn (bookDecisions after) decision)


-- | 評価を始めた機材。以後のテストは envOn 6 以降を使う。
valued :: IO AssetScenario
valued = do
    (s, resource, fact, decision) <- registered
    v <-
        expectCommitted
            ( establishValuation
                (envOn 5)
                s
                (valuationRequest (displayResourceIn (bookAssets s) resource) decision)
            )
    pure (AssetScenario (committedState v) resource fact)


-- | 承認が必要な検証をドメインに尋ね、すべてに理由を付けて締める（利用者の操作と同じ順）。
closedWithAcks :: ([AckRequest] -> Either AppError (Committed r)) -> IO (Committed r)
closedWithAcks attempt = case attempt [] of
    Right c -> pure c
    Left (Rejected [BookClosingError (Unacknowledged checks)]) ->
        expectCommitted (attempt [AckRequest (checkId c) "内容を確認済み" | c <- checks])
    Left e -> fail ("expected a close, got: " <> show e)
