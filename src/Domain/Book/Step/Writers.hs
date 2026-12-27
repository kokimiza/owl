{- | 値を書き換えた記録の控え（eyrie の設計書 3.7）。

並行する二つの書き換えは、どちらの順で当てても断る。後から当てた方を残すと、勝者を並び順で決めることになる。
まったく同じ書き換え（理由も同じ）は一つにまとめ、書いた者をすべて控える。
-}
module Domain.Book.Step.Writers
    ( Standpoint (..)
    , isKnown
    , module Domain.Book.Step.Cell
    , Writers
    , noWriters
    , Claim (..)
    , claim
    , hasWritten
    , Premise (..)
    , Knowledge (..)
    , knowledgeOf
    , entryFrom
    )
where

import Data.Data (Data)
import Data.Map.Strict (Map)
import Data.Maybe (listToMaybe)
import Data.Set (Set)

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Domain.AgentActor (AgentEvent (..), AgentId)
import Domain.Book.Context (Milestone (..))
import Domain.Book.Step.Cell
import Domain.Book.Step.CellOf
import Domain.Book.Step.Wording (Author (..), authorOf)
import Domain.Clearing
    ( ClearingContent
    , ClearingEvent (..)
    , clearingContent
    , contentHasMemo
    , replaces
    )
import Domain.Closing (ClosingEvent (..), closeId)
import Domain.Decision (DecisionEvent (..), DecisionId)
import Domain.Event (DomainEvent (..))
import Domain.Evidence (EvidenceId)
import Domain.Ledger.Journal (JournalEntry, JournalEvent (..), origin, originDecisions)
import Domain.Master.Counterparty (CounterpartyId)
import Domain.Preservation
    ( ObligationId
    , PreservationEvent (..)
    , PreservationRecord (..)
    , obligationEvidence
    , obligationId
    )
import Domain.Reconciliation (ReconciliationEvent (..), isSamePair, unitePairs)
import Domain.Redaction (RedactionEvent (..))
import Domain.Redaction.Concealment (isSameButForWording, wordingOf)
import Domain.Storage (LocationId, StorageEvent (..), Verification (..))
import Domain.Tax (TaxEvent (..))
import Domain.Tax.Registration (RegistrationCheck (..))
import Domain.Taxpayer (PeriodProfile (..), TaxPeriodId, TaxpayerEvent (..))

import Domain.Reporting qualified as Report


-- | 記録を書いた者の立場。@c@ は記録の名前。
data Standpoint c = Standpoint {
    self :: c
    , knows :: c -> Bool
    -- ^ その記録を、書いたときに知っていたか（祖先に持つか）
    }


-- | 自分の記録か、知っていた記録か。
isKnown :: Eq c => Standpoint c -> c -> Bool
isKnown at c = c == self at || knows at c


-- | 書き換えた値と、その文を書いたもの。
data Value = Value DomainEvent (Maybe Companion) Author
    deriving stock (Eq, Show)


-- | 同じ記録の中で続き、合わせて一つの値になるもの。
data Companion
    = -- | 消込の訂正の、新しい内容
      ReplacedBy ClearingContent
    | -- | 判断の確定で作った仕訳
      Drafting JournalEntry
    deriving stock (Data, Eq, Show)


-- | 範囲ごとの、最後の書き換えと、それを書いた者。
data Writers c = Writers {
    cells :: !(Map Cell (Written c))
    , milestones :: !(Map Milestone (Set c))
    -- ^ 締めと報告の段階と、それを記録した者
    , premises :: !(Map Premise (Set c))
    -- ^ 記録の前提と、それを変えた者
    }
    deriving stock (Eq, Show)


data Written c = Written {
    writtenAs :: Value
    , writers :: Set c
    -- ^ 互いに知らない書き手だけ。知っている書き手を残すと、当てた順で控えが変わる
    }
    deriving stock (Eq, Show)


noWriters :: Writers c
noWriters = Writers Map.empty Map.empty Map.empty


data Claim c
    = -- | 何も書き換えないか、今の値を知った上での書き換え
      Writes (Writers c)
    | -- | 知らずに書いた、まったく同じ書き換え。状態は変えない
      Repeats (Writers c)
    | -- | 知らずに書いた、違う書き換え
      Clashes Cell


-- | 一つのイベントの書き換え。@following@ は、同じ記録の中でそれに続くイベント。
claim :: Ord c => Standpoint c -> [DomainEvent] -> DomainEvent -> Writers c -> Claim c
claim at following event kept = case overwritten following event of
    Nothing -> Writes noted
    Just (cell, value) -> case Map.lookup cell (cells kept) of
        Just written
            | not (all (isKnown at) (writers written)) ->
                if writtenAs written `isSameAs` value
                    then
                        Repeats
                            ( put
                                cell
                                written {
                                    writtenAs = unite (writtenAs written) value
                                    , writers = Set.insert (self at) (Set.filter (not . isKnown at) (writers written))
                                    }
                            )
                    else Clashes cell
        _ -> Writes (put cell (Written value (Set.singleton (self at))))
    where
        noted =
            kept {
                milestones = noteWriter at (milestoneOf event) (milestones kept)
                , premises = noteWriter at (premisesIn event) (premises kept)
                }
        put cell written = noted {cells = Map.insert cell written (cells kept)}


{- | 同じ書き換えか（eyrie の設計書 8.4）。

- 照合の組は、根拠が違っても同じ相手なら同じとする。
- OWL が文を作る記録は、文の違いを見ない。人が文を書く記録は、文があれば、いつも違うものとする。
-}
isSameAs :: Value -> Value -> Bool
isSameAs (Value (ReconciliationEvent (ItemsPaired i a)) _ _) (Value (ReconciliationEvent (ItemsPaired j b)) _ _) =
    i == j && isSamePair a b
isSameAs (Value a with Owl) (Value b with' Owl) = isSameButForWording a b && isSameButForWording with with'
isSameAs a b = a == b && not (isWorded a)


isWorded :: Value -> Bool
isWorded (Value event companion _) =
    not (null (wordingOf event)) || case companion of
        Just (ReplacedBy content) -> contentHasMemo content
        Just (Drafting e) -> not (null (wordingOf e))
        Nothing -> False


-- | 一つにまとめた値。文は、当てた順によらないよう、並べて小さい方を残す（"Domain.Book.Step.Wording"）。
unite :: Value -> Value -> Value
unite (Value (ReconciliationEvent (ItemsPaired i a)) companion author) (Value (ReconciliationEvent (ItemsPaired _ b)) _ _) =
    Value (ReconciliationEvent (ItemsPaired i (unitePairs a b))) companion author
unite a@(Value event with _) b@(Value event' with' _)
    | wordingOf (event', with') < wordingOf (event, with) = b
    | otherwise = a


noteWriter :: (Foldable t, Ord c, Ord k) => Standpoint c -> t k -> Map k (Set c) -> Map k (Set c)
noteWriter at keys kept = foldl' (\known key -> Map.insertWith Set.union key (Set.singleton (self at)) known) kept keys


-- | 書いた者が、ほかの記録を知っていたか。@wroteInSame@ は、その範囲を同じ記録の中で書いたか。
data Knowledge = Knowledge {
    wroteInSame :: Cell -> Bool
    , knewCell :: Cell -> Bool
    , knewMilestone :: Milestone -> Bool
    , knewAll :: Premise -> Bool
    -- ^ その前提を変えた記録を、すべて知っていたか
    , knewAny :: Premise -> Bool
    -- ^ その前提を変えた記録を、一つでも知っていたか
    }


knowledgeOf :: Ord c => Standpoint c -> Writers c -> Knowledge
knowledgeOf at kept =
    Knowledge {
        wroteInSame = \cell -> hasWritten at cell kept
        , knewCell = knewCellOf at kept
        , knewMilestone = knewOf at kept
        , knewAll = \premise -> all (isKnown at) (changing premise)
        , knewAny = \premise -> any (isKnown at) (changing premise)
        }
    where
        changing premise = Map.findWithDefault Set.empty premise (premises kept)


-- | その範囲の今の値を、自分が書いたか。
hasWritten :: Ord c => Standpoint c -> Cell -> Writers c -> Bool
hasWritten at cell = maybe False (Set.member (self at) . writers) . Map.lookup cell . cells


-- | その範囲の今の値を書いた者を、知っていたか。控えのない範囲は、知っていたとみなす。
knewCellOf :: Eq c => Standpoint c -> Writers c -> Cell -> Bool
knewCellOf at kept cell = maybe True (any (isKnown at) . writers) (Map.lookup cell (cells kept))


-- | その段階を、書いた者が知っていたか。控えのない段階は、知っていたとみなす。
knewOf :: Eq c => Standpoint c -> Writers c -> Milestone -> Bool
knewOf at kept milestone = maybe True (any (isKnown at)) (Map.lookup milestone (milestones kept))


-- | 後の記録の判断が見る記録のまとまり。
data Premise
    = OfEvidence EvidenceId
    | OfObligation ObligationId
    | OfPeriod TaxPeriodId
    | -- | 仕入先の登録の確認
      OfRegistration CounterpartyId
    | -- | エージェントの停止と失効
      OfAgentStop AgentId
    | OfAgentRevocation AgentId
    | -- | 所在の登録・照合・観測・削除
      OfLocation LocationId
    | -- | 所在を外したこと
      OfLocationRemoval LocationId
    | -- | 原本の抹消の宣言
      OfRedaction EvidenceId
    deriving stock (Eq, Ord, Show)


premisesIn :: DomainEvent -> [Premise]
premisesIn = \case
    PreservationEvent event -> case event of
        EvidenceClassified e _ -> [OfEvidence e]
        ObligationEstablished o -> [OfEvidence (obligationEvidence o), OfObligation (obligationId o)]
        RetentionRecalculated i _ -> [OfObligation i]
        ObligationReleased i _ _ _ -> [OfObligation i]
        PreservationRecorded r -> [OfEvidence (recordEvidence r)]
        PracticeDeclared period _ -> [OfPeriod period]
        InspectionExported {} -> []
        ComplianceAssessed _ -> []
    TaxpayerEvent event -> case event of
        PeriodProfileRecorded p -> [OfPeriod (profilePeriod p)]
        PeriodProfileCorrected p _ -> [OfPeriod (profilePeriod p)]
        TaxpayerRegistered _ _ -> []
        ConsumptionTaxMethodSelected _ -> []
    TaxEvent (RegistrationChecked c) -> [OfRegistration (checkCounterparty c)]
    StorageEvent event -> case event of
        StorageRegistered _ _ -> []
        LocationRegistered i _ _ -> [OfLocation i]
        EvidenceVerified v -> [OfLocation (verifiedLocation v)]
        AvailabilityObserved i _ _ -> [OfLocation i]
        LocationRemoved i _ _ -> [OfLocation i, OfLocationRemoval i]
    RedactionEvent (OriginalRedacted e _ _ _ _) -> [OfRedaction e]
    AgentEvent (AgentSuspendedEvent i _) -> [OfAgentStop i]
    AgentEvent (AgentRevokedEvent i _) -> [OfAgentStop i, OfAgentRevocation i]
    _ -> []


milestoneOf :: DomainEvent -> Maybe Milestone
milestoneOf = \case
    ClosingEvent event -> case event of
        PeriodClosed close -> Just (Closed (closeId close))
        FiscalYearClosed close -> Just (Closed (closeId close))
        PeriodReopened i _ -> Just (Reopened i)
        FiscalYearReopened i _ -> Just (Reopened i)
    ReportEvent event -> Just $ case event of
        Report.ReportFinalized report -> ReportFinalized (Report.finalizedId report)
        Report.ReportApproved i _ -> ReportApproved i
        Report.ReportIssued i _ -> ReportIssued i
    _ -> Nothing


-- | 前の値を消す書き換えなら、その範囲と値。加えるだけの記録にはない。
overwritten :: [DomainEvent] -> DomainEvent -> Maybe (Cell, Value)
overwritten following event = case event of
    ClearingEvent (ClearingCancelled i _) -> Just (ClearingCell i, Value event (replacementOf i) Person)
    DecisionEvent (DecisionConfirmed i) ->
        let
            entry = entryFrom i following
            author = maybe Person (authorOf following . JournalEvent . JournalDrafted) entry
        in
            Just (DecisionCell i, Value event (Drafting <$> entry) author)
    _ -> (,Value event Nothing (authorOf following event)) <$> cellOf event
    where
        replacementOf i =
            listToMaybe
                [ ReplacedBy (clearingContent c)
                | ClearingEvent (ClearingRecorded c) <- take 1 following
                , replaces c == Just i
                ]


-- | その判断から作った、最初の仕訳。
entryFrom :: DecisionId -> [DomainEvent] -> Maybe JournalEntry
entryFrom i following =
    listToMaybe [e | JournalEvent (JournalDrafted e) <- following, i `elem` originDecisions (origin e)]
