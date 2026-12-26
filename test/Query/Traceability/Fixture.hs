-- | Traceability のテストに共通の材料。
module Query.Traceability.Fixture
    ( fst3
    , scenario
    , reportedHistory
    , projectionOf
    , treeNodes
    , seenAbove
    , truncated
    , samePart
    , shuffledHistory
    , Followed (..)
    , followedKind
    , followUps
    , withFollowUps
    , statesOf
    , isReconciliationEvent
    , flatten
    , childrenOf
    )
where

import Data.Foldable (for_, toList)
import Data.Function (on)
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.List (sort)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Time.Calendar (fromGregorian)
import Data.UUID.Types (fromWords)
import Test.QuickCheck

import Application.Command.Book.CreateBook (createBook)
import Application.Command.Clearing.RecordClearing (recordClearing)
import Application.Command.Reporting.FinalizeReport (finalizeReport)
import Application.Command.Transaction.RecordTransaction (recordTransaction)
import Application.Port.Clearing.RecordClearing
    ( AllocationRequest (..)
    , ClearingRequest (..)
    )
import Application.Port.Reporting.FinalizeReport
    ( FinalizeReportRequest (..)
    , ReportRangeRequest (..)
    )
import Application.Port.Resolve.Reference (resolveEntry)
import Application.Port.Transaction.RecordTransaction (RecordTransactionResponse (..))
import Domain.Book
    ( BookState
    , TxHeader (..)
    , applyEvent
    , bookAssessments
    , bookAssets
    , bookChart
    , bookClearing
    , bookClosings
    , bookCounterparties
    , bookDecisions
    , bookEvidence
    , bookFacts
    , bookIngestion
    , bookJournalTemplates
    , bookLedger
    , bookOffices
    , bookPolicies
    , bookReconciliation
    , bookReports
    , emptyBookState
    )
import Domain.Event (DomainEvent (..))
import Domain.Ledger.Journal (EntryId)
import Domain.Reporting (ReportBasis (PostedOnly))
import Domain.Shared.Actor (declaredUser)
import Domain.Shared.Id (Id (..))
import Query.Traceability
import Support.AppFixtures (createRequest, payment, purchase)
import Support.History (History (..), Recorded, commit, recording)

import Domain.Asset qualified as Asset
import Domain.Clearing qualified as Clearing
import Domain.Evidence qualified as Evidence
import Domain.Ingestion qualified as Ingestion
import Domain.Reporting qualified as Report
import Support.Fixtures qualified as Fixtures


fst3 :: (a, b, c) -> a
fst3 (a, _, _) = a


-- | 購入 2 件・支払の後に、小計のある報告書（貸借対照表）と試算表を確定した履歴。
reportedHistory :: IO History
reportedHistory = recording \r -> do
    _ <- commit r "create book" \e s -> createBook e s createRequest
    for_ [purchase, payment, purchase] \request ->
        commit r "record" \e s -> recordTransaction e s request
    for_ [Report.BalanceSheet, Report.TrialBalance] \kind ->
        commit r "finalize" \e s ->
            finalizeReport
                e
                s
                (FinalizeReportRequest kind (AsOf (fromGregorian 2027 12 31)) PostedOnly Nothing [] Nothing)


-- | 購入（未払金 100,000）→ 一部支払（60,000）→ 消込（60,000）の履歴。
scenario :: IO (History, EntryId, EntryId)
scenario = do
    boughtRef <- newRef
    paidRef <- newRef
    history <- recording \r -> do
        _ <- commit r "create book" \e s -> createBook e s createRequest
        bought <- commit r "purchase" \e s -> recordTransaction e s purchase
        paid <- commit r "payment" \e s -> recordTransaction e s payment
        writeRef boughtRef (responseEntry bought)
        writeRef paidRef (responseEntry paid)
        _ <-
            commit r "clearing" \e s ->
                recordClearing
                    e
                    s
                    ClearingRequest {
                        crAccount = "2012"
                        , crDate = fromGregorian 2027 2 28
                        , crAllocations =
                            [AllocationRequest (responseEntry bought <> "/2") (responseEntry paid <> "/1") 60000]
                        , crMemo = Nothing
                        }
        pure ()
    boughtText <- readRef boughtRef
    paidText <- readRef paidRef
    case ( resolveEntry (bookLedger (historyState history)) boughtText
         , resolveEntry (bookLedger (historyState history)) paidText
         ) of
        (Right bought, Right paid) -> pure (history, bought, paid)
        _ -> fail "scenario entries do not resolve"
    where
        newRef = do
            ref <- newIORef ""
            pure ref
        writeRef = writeIORef
        readRef = readIORef


projectionOf :: History -> IO TraceProjection
projectionOf history =
    case projectTrace [(header, toList events) | (header, events) <- historyTxs history] of
        Right projection -> pure projection
        Left err -> fail ("projection failed: " <> show err)


treeNodes :: TraceTree -> [NodeRef]
treeNodes = \case
    TraceNode summary children -> summaryRef summary : concatMap (treeNodes . snd) children
    SeenAbove ref -> [ref]
    Truncated _ -> []


seenAbove :: TraceTree -> [NodeRef]
seenAbove = \case
    TraceNode _ children -> concatMap (seenAbove . snd) children
    SeenAbove ref -> [ref]
    Truncated _ -> []


truncated :: TraceTree -> [Int]
truncated = \case
    TraceNode _ children -> concatMap (truncated . snd) children
    SeenAbove _ -> []
    Truncated n -> [n]


-- | 二つの状態で、その部分が同じか。
samePart :: Part -> BookState -> BookState -> Bool
samePart = \case
    PartEvidence -> (==) `on` bookEvidence
    PartIngestion -> (==) `on` bookIngestion
    PartFacts -> (==) `on` bookFacts
    PartPolicies -> (==) `on` bookPolicies
    PartDecisions -> (==) `on` bookDecisions
    PartLedger -> (==) `on` bookLedger
    PartClearing -> (==) `on` bookClearing
    PartReconciliation -> (==) `on` bookReconciliation
    PartReports -> (==) `on` bookReports
    PartClosings -> (==) `on` bookClosings
    PartAssets -> (==) `on` bookAssets
    PartAssessments -> (==) `on` bookAssessments
    PartChart -> (==) `on` bookChart
    PartOffices -> (==) `on` bookOffices
    PartCounterparties -> (==) `on` bookCounterparties
    PartTemplates -> (==) `on` bookJournalTemplates


{- | 記録した履歴のイベントから作る、ランダムな履歴：イベントの一部を落とし、半分は順を保ち、半分は並べ替えて、
同じ Tx の並び（ヘッダ）に配り直す（空の Tx もできる）。'applyEvent' は検証しないので、どの並びでも状態になる
（組にした後で明細が現れるような、記録では起きない順も試す）。
-}
shuffledHistory :: [Recorded] -> Gen [(TxHeader, [DomainEvent])]
shuffledHistory recorded = do
    let
        headers = map fst recorded
        events = concatMap (toList . snd) recorded
    chosen <- sublistOf events
    kept <- oneof [pure chosen, shuffle chosen]
    slots <- sort <$> vectorOf (length kept) (choose (0, length headers - 1))
    pure [(h, [e | (slot, e) <- zip slots kept, slot == i]) | (i, h) <- zip [0 ..] headers]


-- | 識別子で範囲を絞って作り直すもののうち、記録の後に別のイベントが変えるもの（'followUps'）。
data Followed
    = FollowedEvidence
    | FollowedLink
    | FollowedObservation
    | FollowedClearing
    | FollowedReport
    | FollowedResource
    deriving stock (Bounded, Enum, Eq, Ord, Show)


followedKind :: DomainEvent -> Maybe Followed
followedKind = \case
    EvidenceEvent (Evidence.EvidenceAcquired _) -> Just FollowedEvidence
    EvidenceEvent (Evidence.EvidenceLinked _) -> Just FollowedLink
    IngestionEvent (Ingestion.StatementImported _ (_ : _)) -> Just FollowedObservation
    ClearingEvent (Clearing.ClearingRecorded _) -> Just FollowedClearing
    ReportEvent (Report.ReportFinalized _) -> Just FollowedReport
    AssetEvent (Asset.ResourceRegistered _) -> Just FollowedResource
    _ -> Nothing


{- | 記録したものを後から変えるイベント。射影は検証しないので、業務上は続かない組（差し替えの後の取下げなど）も混ぜる。
もとの履歴だけでは、変わったものを作り直さない誤りを見つけられない。
-}
followUps :: DomainEvent -> [DomainEvent]
followUps = \case
    EvidenceEvent (Evidence.EvidenceAcquired e) ->
        map
            EvidenceEvent
            [ Evidence.EvidenceSuperseded (Evidence.evidenceId e) (Id (fromWords 9 9 9 9)) changed
            , Evidence.EvidenceWithdrawn (Evidence.evidenceId e) changed
            ]
    EvidenceEvent (Evidence.EvidenceLinked link) -> [EvidenceEvent (Evidence.EvidenceUnlinked (Evidence.linkId link) changed)]
    IngestionEvent (Ingestion.StatementImported _ observations) ->
        concat
            [ map
                IngestionEvent
                [ Ingestion.ObservationMarkedDuplicate i (Id (fromWords 9 9 9 8)) changed
                , Ingestion.ObservationIdentified i (Id (fromWords 9 9 9 7)) (declaredUser "owner") changed
                , Ingestion.ObservationUnresolved i changed
                ]
            | i <- map Ingestion.observationId observations
            ]
    ClearingEvent (Clearing.ClearingRecorded c) -> [ClearingEvent (Clearing.ClearingCancelled (Clearing.clearingId c) changed)]
    _ -> []
    where
        changed = Fixtures.reason "後からの変更"


-- | 最後の Tx に 'followUps' を足す（'shuffledHistory' が Tx に散らす）。
withFollowUps :: [Recorded] -> [Recorded]
withFollowUps recorded = case reverse recorded of
    (header, events) : earlier -> reverse ((header, foldl' snoc events more) : earlier)
    [] -> []
    where
        more = concatMap followUps (concatMap (toList . snd) recorded)
        snoc (e :| es) x = e :| (es <> [x])


-- | 履歴を順に適用した、Tx ごとの状態（最初は空の状態）。
statesOf :: [(TxHeader, [DomainEvent])] -> [BookState]
statesOf = scanl (\s (_, es) -> foldl' applyEvent s es) emptyBookState


isReconciliationEvent :: DomainEvent -> Bool
isReconciliationEvent = \case
    ReconciliationEvent _ -> True
    _ -> False


flatten :: TraceTree -> [TraceTree]
flatten tree@(TraceNode _ children) = tree : concatMap (flatten . snd) children
flatten tree = [tree]


childrenOf :: TraceTree -> [(Edge, TraceTree)]
childrenOf (TraceNode _ children) = children
childrenOf _ = []
