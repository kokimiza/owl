{- | 値を書き換えた記録の控え（eyrie の設計書 3.7）。

並行する二つの書き換えは、どちらの順で当てても断る。後から当てた方を残すと、勝者を並び順で決めることになる。
まったく同じ書き換え（理由も同じ）は一つにまとめ、書いた者をすべて控える。
-}
module Domain.Book.Step.Writers
    ( module Domain.Book.Step.Standpoint
    , module Domain.Book.Step.Cell
    , Writers
    , noWriters
    , Claim (..)
    , claim
    , creatorsOf
    , hasWritten
    , Premise (..)
    , Knowledge (..)
    , knowledgeOf
    , entryFrom
    )
where

import Data.Map.Strict (Map)
import Data.Set (Set)

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Domain.AgentActor (AgentEvent (..), AgentId)
import Domain.Book.Context (Milestone (..))
import Domain.Book.Step.Cell
import Domain.Book.Step.Standpoint
import Domain.Book.Step.Value
import Domain.Closing (ClosingEvent (..), closeId)
import Domain.Event (DomainEvent (..))
import Domain.Evidence (EvidenceEvent (EvidenceAcquired), EvidenceId, evidenceId)
import Domain.Label (LabelEvent (..), LabelName)
import Domain.Master.Counterparty (CounterpartyId)
import Domain.Preservation
    ( ObligationId
    , PreservationEvent (..)
    , PreservationRecord (..)
    , obligationEvidence
    , obligationId
    )
import Domain.Redaction (RedactedValue (..), RedactionEvent (..))
import Domain.Shared.Id (Id, Kind (KTx))
import Domain.Storage (LocationId, StorageEvent (..), Verification (..))
import Domain.Tax (TaxEvent (..))
import Domain.Tax.Registration (RegistrationCheck (..))
import Domain.Taxpayer (PeriodProfile (..), TaxPeriodId, TaxpayerEvent (..))

import Domain.Reporting qualified as Report


-- | 範囲ごとの、最後の書き換えと、それを書いた者。
data Writers c = Writers {
    cells :: !(Map Cell (Written c))
    , creations :: !(Map Cell (Written c))
    -- ^ 記録の作成と、それを書いた者。後で直されても残す
    , milestones :: !(Map Milestone (Set c))
    -- ^ 締めと報告の段階と、それを記録した者
    , premises :: !(Map Premise (Set c))
    -- ^ 記録の前提と、それを変えた者
    }
    deriving stock (Eq, Show)


data Written c = Written {
    writtenAs :: !Value
    , writers :: !(Set c)
    -- ^ 互いに知らない書き手だけ。知っている書き手を残すと、当てた順で控えが変わる
    }
    deriving stock (Eq, Show)


noWriters :: Writers c
noWriters = Writers Map.empty Map.empty Map.empty Map.empty


data Claim c
    = -- | 何も書き換えないか、今の値を知った上での書き換え
      Writes (Writers c)
    | -- | 知らずに書いた、まったく同じ書き換え。状態は変えない
      Repeats (Writers c)
    | -- | 知らずに書いた、同じ記録の作成。先の作成を知る者が、もう直している。直した内容を残す
      Outrun (Writers c)
    | -- | 知らずに書いた、違う書き換え
      Clashes Cell


{- | 一つのイベントの書き換え。@following@ は、同じ記録の中でそれに続くイベント。

記録の作成は、後の直しと分けて控える。並行した同じ作成は、直しの前に届いても後に届いても、直した内容を変えない。
直した者は、同じ作成のどれか一つを知っていればよい。
-}
claim :: Ord c => Standpoint c -> [DomainEvent] -> DomainEvent -> Writers c -> Claim c
claim at following event kept = case overwritten following event of
    Nothing -> Writes noted
    Just (cell, value) -> case (Map.lookup cell (creations kept), Map.lookup cell (cells kept)) of
        (Just creation, Just current)
            | isCreation value -> case joining creation of
                _ | any (isKnown at) (writers creation) -> Writes (put cell (alone value) noted)
                Just joined
                    | isCreation (writtenAs current) -> Repeats (putCreation cell joined (put cell joined noted))
                    | isEdit (writtenAs current) -> Outrun (putCreation cell joined noted)
                _ -> Clashes cell
            | isCreation (writtenAs current) && isEdit value ->
                if any (isKnown at) (writers creation) then Writes (put cell (alone value) noted) else Clashes cell
            | not (isEdit value || all (isKnown at) (writers creation)) -> Clashes cell
        (_, Just written)
            | not (all (isKnown at) (writers written)) ->
                maybe (Clashes cell) (\joined -> Repeats (put cell joined noted)) (joining written)
        _
            | isCreation value -> Writes (putCreation cell (alone value) (put cell (alone value) noted))
            | otherwise -> Writes (put cell (alone value) noted)
        where
            alone v = Written v (Set.singleton (self at))
            joining written
                | writtenAs written `isSameAs` value =
                    Just
                        written {
                            writtenAs = unite (writtenAs written) value
                            , writers = Set.insert (self at) (Set.filter (not . isKnown at) (writers written))
                            }
                | otherwise = Nothing
    where
        noted =
            kept {
                milestones = noteWriter at (milestoneOf event) (milestones kept)
                , premises = noteWriter at (premisesIn event) (premises kept)
                }
        put cell written state = state {cells = Map.insert cell written (cells state)}
        putCreation cell written state = state {creations = Map.insert cell written (creations state)}


-- | その範囲の記録を作った者のすべて。並行した同じ作成は一つにまとめているので、二つ以上になりうる。
creatorsOf :: Cell -> Writers c -> Set c
creatorsOf cell = maybe Set.empty writers . Map.lookup cell . creations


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
    | -- | その名前のラベルを付けたこと
      OfLabel LabelName
    | -- | その値を抹消したこと
      OfValueRedacted (Id 'KTx) Int
    deriving stock (Eq, Ord, Show)


premisesIn :: DomainEvent -> [Premise]
premisesIn = \case
    -- 取得の時刻は評価の前提になる。並行した登録があれば、早い方に変わりうる
    EvidenceEvent (EvidenceAcquired e) -> [OfEvidence (evidenceId e)]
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
    RedactionEvent (ValuesRedacted values _ _) ->
        [OfValueRedacted (redactedTx v) (redactedSlot v) | v <- foldr (:) [] values]
    LabelEvent (LabelAttached name _) -> [OfLabel name]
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
