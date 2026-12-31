{- | 届いた記録を、それを書いた時点の状態に当てる（eyrie の設計書 3.6・8.4）。

記録されたイベントから元の操作を組み立て直し、記録するときと同じ判断（"Domain.Book" の 'decideReceived'）をやり直して、
同じイベントになることを求める。検証を二重に書かないので、記録できたものを断らず、記録できないものを受け入れない。
並行した記録の扱いで、記録するときの判断と違えるところだけを、ここに書く。

まだ対応していない種類の記録は 'NotJudged' として断る。検証しないまま受け入れない。
-}
module Domain.Book.Step
    ( Standpoint (..)
    , Enrolled (..)
    , Backing (..)
    , Judged (..)
    , nothingJudged
    , Refusal (..)
    , step
    , stepWithRedactableSlots
    , predictPosting
    , recordersOf
    )
where

import Control.Monad (foldM, guard, unless, when)
import Data.Bifunctor (bimap, first)
import Data.Foldable (toList, traverse_)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict (Map)
import Data.Maybe (isJust, isNothing, listToMaybe)
import Data.Set (Set)
import Data.Text (Text)
import Data.Time.Calendar (addDays)
import Data.Time.Clock (UTCTime, utctDay)

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Domain.Book (BookCommand (..), BookError (..), decideReceived)
import Domain.Book.Effect (closingEvent)
import Domain.Book.RedactionScope (describedEvidence, lastUsedIn)
import Domain.Book.State
import Domain.Book.Step.Agent
import Domain.Book.Step.Asset
import Domain.Book.Step.Attribution
import Domain.Book.Step.ClosingReview
import Domain.Book.Step.Contract
import Domain.Book.Step.Directory
import Domain.Book.Step.Entitlement
import Domain.Book.Step.Entry
import Domain.Book.Step.EqualClearings
import Domain.Book.Step.Judgement
import Domain.Book.Step.Management
import Domain.Book.Step.Personnel
import Domain.Book.Step.Preservation
import Domain.Book.Step.Refusal
import Domain.Book.Step.Report
import Domain.Book.Step.Restoration
import Domain.Book.Step.Statement
import Domain.Book.Step.Storage
import Domain.Book.Step.Tax
import Domain.Book.Step.Writers
import Domain.Event (DomainEvent (..))
import Domain.Shared.Id (Id, Kind (KTx))

import Domain.Assessment qualified as Assessment
import Domain.Book.Account qualified as Account
import Domain.Book.Context qualified as BookContext
import Domain.Book.Settings qualified as Settings
import Domain.Clearing qualified as Clearing
import Domain.Closing qualified as Closing
import Domain.Contract qualified as Contract
import Domain.Decision qualified as Decision
import Domain.EntityLifecycle qualified as Lifecycle
import Domain.Evidence qualified as Evidence
import Domain.Fact qualified as Fact
import Domain.Label qualified as Label
import Domain.Ledger.Journal qualified as Journal
import Domain.LegalRule qualified as LegalRule
import Domain.Master.Counterparty qualified as Counterparty
import Domain.Master.JournalTemplate qualified as JournalTemplate
import Domain.Master.Office qualified as Office
import Domain.Period.FiscalYear qualified as Period
import Domain.Preservation qualified as Preservation
import Domain.ProductionProject qualified as ProductionProject
import Domain.Reconciliation qualified as Reconciliation
import Domain.Redaction qualified as Redaction
import Domain.Reporting qualified as Report
import Domain.Royalty qualified as Royalty
import Domain.Storage qualified as Storage
import Domain.TaxReturn qualified as TaxReturn


-- | 当て終えた状態。
data Judged c = Judged {
    judgedBook :: BookState
    , judgedWriters :: Writers c
    , judgedClearings :: EqualClearings c
    , judgedDirectory :: Directory c
    , judgedRoster :: Roster c
    , judgedTransactions :: Map (Id 'KTx) c
    -- ^ 当て終えた記録の、帳簿の中での識別子と名前。記録を指すラベルの付け先を、これで引く
    , judgedOrder :: Map (Int, c) [DomainEvent]
    , judgedBasis :: !BookState
    {- ^ 最初の記録の直前の帳簿を保つ。引き継ぎの条件式が未評価だと、前の Judged への
    参照が鎖になって過去の状態を保持し続けるため、ここで基準を確定する。
    -}
    , judgedEventHistory :: Map (Id 'KTx) [DomainEvent]
    , judgedValueSlots :: Map (Id 'KTx) [(Int, Int, Text)]
    , judgedRecordedAt :: Map (Id 'KTx) UTCTime
    }
    deriving stock (Eq, Show)


nothingJudged :: Judged c
nothingJudged =
    Judged
        emptyBookState
        noWriters
        noClearings
        noDirectory
        noRoster
        Map.empty
        Map.empty
        emptyBookState
        Map.empty
        Map.empty
        Map.empty


-- | その記録を作ったもののすべて。二つ以上なら、画面に示していない文や登録が履歴にある。
recordersOf :: Cell -> Judged c -> Set c
recordersOf cell = creatorsOf cell . judgedWriters


-- | 一つの記録のイベントを順に当てる。一つでも断れば、記録の全体を当てない。先に、書いた者の権限で足りるかを確かめる。
step :: Ord c => Standpoint c -> [DomainEvent] -> Judged c -> Either Refusal (Judged c)
step = stepWithRedactableSlots []


{- | 値の抹消宣言を、保存形式から得た欄番号・イベント番号と実際の履歴に照らして再判定する。
Infrastructure が保存形式から欄番号を渡し、Domain が対象記録・値の利用期間・書き手の知識を確認する。
-}
stepWithRedactableSlots
    :: Ord c
    => [(Int, Int, Text)]
    -> Standpoint c
    -> [DomainEvent]
    -> Judged c
    -> Either Refusal (Judged c)
stepWithRedactableSlots slots at events judged =
    checkEntitlement at events (judgedDirectory judged)
        *> checkAttribution at events
        *> checkRecovery at events (judgedRoster judged)
        *> (enterRecord slots at events judged <$> judgeAll (map named events) judged)
    where
        judgeAll [] state = Right state
        judgeAll (event : following) state = do
            (next, remaining) <- judge at event following state
            judgeAll remaining next
        named = \case
            ClearingEvent clearing ->
                ClearingEvent (Clearing.namingRepresentatives (bookClearing (judgedBook judged)) clearing)
            event -> event


{- | 一つの伝票の採用を仮定した次の状態。各イベントの上書きがすべて Writes なら、
成功した judge と reflect は、記録された列に同じ written を順に適用する。
同一視・競合・取消・消込など別の反映方法が必要な記録は予測しない。
-}
predictPosting
    :: Ord c
    => [(Int, Int, Text)] -> Standpoint c -> [DomainEvent] -> Judged c -> Maybe (Judged c)
predictPosting slots at events judged = do
    guard (posting events)
    enterRecord slots at events judged <$> project judged events
    where
        posting ( FactEvent (Fact.FactRecorded _) : DecisionEvent (Decision.DecisionProposed _)
                        : DecisionEvent (Decision.DecisionConfirmed _)
                        : rest
                    ) = journal rest
        posting rest = journal rest
        journal [JournalEvent (Journal.JournalDrafted _), JournalEvent (Journal.JournalPosted _ _)] = True
        journal _ = False
        project before [] = Just before
        project before (event : rest) = case claim at rest event (judgedWriters before) of
            Writes kept -> project (written before event kept) rest
            _ -> Nothing


enterRecord
    :: Ord c
    => [(Int, Int, Text)] -> Standpoint c -> [DomainEvent] -> Judged c -> Judged c -> Judged c
enterRecord slots at events judged after = entered
    where
        -- 祖先の最大の深さの次に置く。同じ深さの記録は識別子順にし、受信順に依存させない。
        depth = case [n | ((n, commit), _) <- Map.toDescList (judgedOrder judged), knows at commit] of
            [] -> 0
            n : _ -> n + 1
        entered =
            after {
                judgedRoster = enterChanges (self at) (carried (backing at)) (judgedRoster after)
                , judgedTransactions = Map.insert (selfTx at) (self at) (judgedTransactions after)
                , judgedOrder = Map.insert (depth, self at) events (judgedOrder judged)
                , judgedBasis = if null (judgedOrder judged) then judgedBook judged else judgedBasis judged
                , judgedEventHistory = Map.insert (selfTx at) events (judgedEventHistory after)
                , judgedValueSlots = Map.insert (selfTx at) slots (judgedValueSlots after)
                , judgedRecordedAt = Map.insert (selfTx at) (writtenAt at) (judgedRecordedAt after)
                }


redactableValue
    :: Standpoint c
    -> Judged c
    -> Redaction.RedactedValue
    -> Maybe Redaction.RedactableValue
redactableValue viewpoint state value = do
    commit <- Map.lookup (Redaction.redactedTx value) (judgedTransactions state)
    guard (knows viewpoint commit)
    recordedEvents <- Map.lookup (Redaction.redactedTx value) (judgedEventHistory state)
    actualEvent <- listToMaybe (drop (Redaction.redactedEvent value) recordedEvents)
    recordedSlots <- Map.lookup (Redaction.redactedTx value) (judgedValueSlots state)
    guard
        ( (Redaction.redactedSlot value, Redaction.redactedEvent value, Redaction.redactedField value)
            `elem` recordedSlots
        )
    let
        history =
            [ (tx, at, events)
            | (tx, events) <- Map.toList (judgedEventHistory state)
            , Just parent <- [Map.lookup tx (judgedTransactions state)]
            , knows viewpoint parent
            , Just at <- [Map.lookup tx (judgedRecordedAt state)]
            ]
    lastDay <- lastUsedIn history (Redaction.redactedTx value) actualEvent
    guard (Redaction.redactedLastDay value == lastDay)
    pure
        Redaction.RedactableValue {
            valueTx = Redaction.redactedTx value
            , valueSlot = Redaction.redactedSlot value
            , valueEvent = Redaction.redactedEvent value
            , valueField = Redaction.redactedField value
            , valueLastDay = Redaction.redactedLastDay value
            , valueEvidence = describedEvidence actualEvent
            }


firstRedactedField :: NonEmpty Redaction.RedactedValue -> Text
firstRedactedField (value :| _) = Redaction.redactedField value


-- | 先頭のイベントから始まる一つの操作を当て、残りのイベントを返す。
judge
    :: Ord c
    => Standpoint c
    -> DomainEvent
    -> [DomainEvent]
    -> Judged c
    -> Either Refusal (Judged c, [DomainEvent])
judge at event following judged = case event of
    JournalEvent (Journal.EntriesDistinguished i others reason) -> do
        next <-
            foldM
                (judgeDistinction at)
                judged
                [Journal.EntriesDistinguished i (other :| []) reason | other <- toList others]
        pure (next, following)
    MembershipEvent _ -> personnel
    ActorEvent _ -> personnel
    _ -> case claim at following event (judgedWriters judged) of
        Clashes cell -> Left (OverwritesUnknown cell)
        Repeats kept -> (\state -> (judged {judgedBook = state, judgedWriters = kept}, following)) <$> repeated
        Outrun kept -> Right (judged {judgedWriters = kept}, following)
        Writes kept
            | isAlreadyThere event book -> Right (judged, following)
            | otherwise -> case event of
                ClearingEvent (Clearing.ClearingRecorded c) -> (,following) <$> judgeClearing at c judged
                _ -> do
                    decideAgain <-
                        maybe
                            (Left (NotJudged event))
                            Right
                            (redecided at known knewTransaction judged event following book)
                    again <- first NotAllowed (decideAgain book)
                    (more, remaining) <-
                        maybe (Left (DecidedOtherwise event again)) Right (matchOperation book again event following)
                    checkOthers
                    checkSettled event
                    traverse_ (checkSettled . fst) more
                    -- 先頭は同じ書き手・同じ後続列で照合済み。後続だけは一件ずつ反映後の状態で調べる。
                    next <- foldM (reflect at) (written judged event kept) more
                    pure (next, remaining)
    where
        book = judgedBook judged
        -- 端末と利用者は、帳簿の状態ではなく、名簿と権限の状態から引く
        personnel = do
            checkPersonnel at (Settings.bookId <$> bookIdentity book) event following (judgedDirectory judged)
            pure (judged {judgedDirectory = writeDown at event (judgedDirectory judged)}, following)
        known = knowledgeOf at (judgedWriters judged)
        -- 帳簿にあるかではなく、書いた者が知っていたかを見る。前者は、当てた順で答えが変わる
        knewTransaction tx = maybe False (knows at) (Map.lookup tx (judgedTransactions judged))
        -- 同じ相手への対応付けは、根拠が違っても一つにまとめる。まとめる前に、その根拠を確かめる
        repeated = case event of
            ReconciliationEvent (Reconciliation.ItemsPaired i pair)
                | pair `notElem` pairsOf i -> do
                    again <- first NotAllowed (redecideSamePair (knewCell known) i pair book)
                    unless (again == [event]) (Left (DecidedOtherwise event again))
                    pure (applyEvent book event)
            _ -> Right (adoptWording event book)
        pairsOf i =
            maybe
                []
                Reconciliation.reconciliationPairs
                (Reconciliation.findReconciliation i (bookReconciliation book))
        checkSettled = \case
            ContractEvent (Contract.SettlementAssigned i settlement) ->
                traverse_ (Left . OverwritesUnknown) (findExceeding (knewCell known) i settlement book)
            _ -> Right ()
        -- 保存評価だけは締めた側の前提で照合する。並行する記録がなければ再生は要らない。
        atClosing
            | all (knows at . snd) (Map.keys (judgedOrder judged)) = book
            | otherwise =
                foldl'
                    (foldl' applyEvent)
                    (judgedBasis judged)
                    [events | ((_, commit), events) <- Map.toAscList (judgedOrder judged), knows at commit]
        checkOthers = case event of
            -- 転記した人が見ていない直しを、転記したことにしない
            JournalEvent (Journal.JournalPosted i _) ->
                unless (knewCell known (EntryCell i)) (Left (OverwritesUnknown (EntryCell i)))
            ClearingEvent (Clearing.ClearingCancelled i _)
                | Just c <- Clearing.findClearing i (bookClearing book) ->
                    unless (isKnownThroughout at c (judgedClearings judged)) (Left (OverwritesUnknown (ClearingCell i)))
            ClosingEvent closing | Just close <- closeIn closing -> case findUnseen (writtenAt at) book atClosing close of
                [] -> Right ()
                unseen -> Left (MissedByClosing unseen)
            AssessmentEvent (Assessment.AssessmentProposed assessment) ->
                case Assessment.assessmentContent assessment of
                    Assessment.ErrorContent _ learned _ _ _ _ _ -> dated (knownDay learned)
                    Assessment.MaterialityContent {} -> Right ()
            FactEvent (Fact.FactRecorded fact) ->
                dated (knownDay (Fact.revisionKnownOn (Fact.currentRevision fact)))
            FactEvent (Fact.FactRevised _ revision) -> dated (knownDay (Fact.revisionKnownOn revision))
            FactEvent (Fact.FactRetracted _ _ learned) -> dated (knownDay learned)
            PreservationEvent (Preservation.ObligationReleased _ _ day _) -> dated day
            ReportEvent (Report.ReportFinalized report)
                | isJust (Report.amendedTarget (Report.reportLineage (Report.finalizedEdition report))) ->
                    Right ()
                | otherwise ->
                    unless
                        (knewTransaction (Report.reportAt (Report.finalizedSpec report)))
                        (Left UnknownReportBase)
            LifecycleEvent (Lifecycle.GoingConcernAssessmentRecorded _ input) ->
                traverse_
                    (Left . OverwritesUnknown)
                    ( filter
                        (not . knewCell known)
                        (map GoingConcernCell (Lifecycle.findContradicting input (bookLifecycle book)))
                    )
            _ -> Right ()
        -- 記録した日は、書いた人の時間帯の日である。時刻は世界時なので、その日の翌日までを許す
        dated day =
            unless (day <= addDays 1 (utctDay (writtenAt at))) (Left (DatedAfterRecording day))
        knownDay = \case
            Fact.Declared day -> day
            Fact.DefaultedToRecordedDay day -> day


{- | 判断と記録の先頭が一致したら、同じ操作の残りと次の操作を分ける。
上書きの判定には、各イベントに続く元の列をそのまま渡す。
-}
matchOperation
    :: BookState
    -> [DomainEvent]
    -> DomainEvent
    -> [DomainEvent]
    -> Maybe ([(DomainEvent, [DomainEvent])], [DomainEvent])
matchOperation _ [] _ _ = Nothing
matchOperation book (mine : more) event following = do
    guard (same mine event)
    match more following
    where
        same a b = isSameEvent a b || isSameReversal book a b
        match [] rest = Just ([], rest)
        match (_ : _) [] = Nothing
        match (a : as) (b : bs) = do
            guard (same a b)
            (matched, rest) <- match as bs
            pure ((b, bs) : matched, rest)


written :: Judged c -> DomainEvent -> Writers c -> Judged c
written judged event kept = judged {judgedBook = applyEvent (judgedBook judged) event, judgedWriters = kept}


-- | 判断を終えたイベントを状態に反映し、書いた者を控える。
reflect
    :: Ord c => Standpoint c -> Judged c -> (DomainEvent, [DomainEvent]) -> Either Refusal (Judged c)
reflect at judged (event, following) = case claim at following event (judgedWriters judged) of
    Clashes cell -> Left (OverwritesUnknown cell)
    Repeats kept ->
        Right judged {judgedBook = adoptWording event (judgedBook judged), judgedWriters = kept}
    Outrun kept -> Right judged {judgedWriters = kept}
    Writes kept -> Right (written judged event kept)


judgeDistinction
    :: Ord c => Standpoint c -> Judged c -> Journal.JournalEvent -> Either Refusal (Judged c)
judgeDistinction at judged distinction = case claim at [] event (judgedWriters judged) of
    Clashes cell -> Left (OverwritesUnknown cell)
    Repeats kept -> Right judged {judgedWriters = kept}
    Outrun kept -> Right judged {judgedWriters = kept}
    Writes kept -> do
        case distinction of
            Journal.EntriesDistinguished a (b :| _) _
                | problems@(_ : _) <- Journal.validateDistinction (bookLedger (judgedBook judged)) a b ->
                    Left (NotAllowed (map BookJournalError problems))
            _ -> Right ()
        Right (written judged event kept)
    where
        event = JournalEvent distinction


{- | 並行して記録された同じ消込は、残高の上限を確かめる前に一つにまとめる。全額の消込を二台で記録しても、超過にしない。

取り消した組には加えない。取り消した人はその記録を知らず、書いた人は取消を知らないので、人が選ぶ。
-}
judgeClearing
    :: Ord c => Standpoint c -> Clearing.Clearing -> Judged c -> Either Refusal (Judged c)
judgeClearing at c judged = case Set.lookupMin (membersAt place groups) of
    Just (present, _) -> do
        unless (isNothing (Clearing.findClearing i clearings)) duplicate
        when
            (maybe True Clearing.isCancelled (Clearing.findClearing present clearings))
            (Left (OverwritesUnknown (ClearingCell present)))
        -- メモの文が同じかは分からないので、まとめずに人が選ぶ
        when
            (Clearing.contentHasMemo (Clearing.clearingContent c))
            (Left (OverwritesUnknown (ClearingCell present)))
        validateReplaced
        pure joined {judgedBook = uniteClearings present c book}
    Nothing -> do
        again <-
            first
                NotAllowed
                (decideReceived (WriteClearing (Clearing.commandOf (Clearing.ClearingRecorded c))) book)
        unless
            (again == [ClearingEvent (Clearing.ClearingRecorded (Clearing.withoutReplaced c))])
            (Left (DecidedOtherwise event again))
        validateReplaced
        pure joined {judgedBook = applyEvent book event}
    where
        i = Clearing.clearingId c
        event = ClearingEvent (Clearing.ClearingRecorded c)
        book = judgedBook judged
        clearings = bookClearing book
        groups = judgedClearings judged
        place = placeOf at c groups
        joined = judged {judgedClearings = join at c place groups}
        duplicate = Left (NotAllowed [BookClearingError (Clearing.DuplicateClearingId i)])
        -- 訂正の新しい消込は、元の消込の取消と同じ記録の中にある
        validateReplaced = case Clearing.replaces c of
            Just old | not (hasWritten at (ClearingCell old) (judgedWriters judged)) -> Left (DecidedOtherwise event [])
            _ -> Right ()


{- | 書いた者が知らなくても、同じ記録なら一つにまとめるもの。追記しかできず、書き換えの控えを持たない。

年度は、手で追加した端末と、締めで自動で作った端末が、並行して同じものを作る。法令の規則は、それぞれの端末が同じ版を採用する。
保存先は、同じものを使う端末がそれぞれ登録する。
-}
isAlreadyThere :: DomainEvent -> BookState -> Bool
isAlreadyThere event book = case event of
    PeriodEvent (Period.FiscalYearAdded year) -> year `elem` Period.fiscalYears (bookYears book)
    LegalRuleEvent (LegalRule.RuleSetAdopted set) ->
        LegalRule.findRuleSet (LegalRule.ruleSetVersion set) (bookLegalRules book) == Just set
    StorageEvent (Storage.StorageRegistered i input) ->
        (Storage.storageInput <$> Storage.findStorage i (bookStorage book)) == Just input
    _ -> False


closeIn :: Closing.ClosingEvent -> Maybe Closing.PeriodClose
closeIn = \case
    Closing.PeriodClosed close -> Just close
    Closing.FiscalYearClosed close -> Just close
    _ -> Nothing


-- | 記録したときの判断をやり直す。まだ対応していない種類なら 'Nothing'。
redecided
    :: Standpoint c
    -> Knowledge
    -> (Id 'KTx -> Bool)
    -> Judged c
    -> DomainEvent
    -> [DomainEvent]
    -> BookState
    -> Maybe (BookState -> Either [BookError] [DomainEvent])
redecided at known knewTransaction judged event following book = case event of
    BookEvent (Settings.BookCreated created) -> Just \state ->
        if isJust (bookIdentity state)
            then Left [BookAlreadyCreated]
            else
                bimap
                    (map BookSettingError)
                    (pure . BookEvent)
                    (Settings.createBook (Settings.bookId created) (Settings.bookContents created))
    BookEvent (Settings.BookSettingChanged _ new reason) -> command (ChangeBookSetting new reason)
    AccountEvent account -> command (WriteAccount (Account.commandOf account))
    PeriodEvent period -> command (WritePeriod (Period.commandOf period))
    JournalEvent journal -> redecideEntry (knewCell known) journal following (bookLedger book)
    ClearingEvent clearing -> command (WriteClearing (Clearing.commandOf clearing))
    ClosingEvent closing -> case closing of
        Closing.PeriodReopened i reason -> reopen i reason
        Closing.FiscalYearReopened i reason -> reopen i reason
        _ -> (\close state -> redecideClosing state close following) <$> closeIn closing
    PolicyEvent policy -> Just (redecidePolicy policy)
    DecisionEvent decision -> redecideDecision (wroteInSame known) decision following
    AssessmentEvent assessment -> Just (redecideAssessment (wroteInSame known) (knewMilestone known) assessment)
    FactEvent fact -> Just (maybe (const (Right [])) (decideReceived . WriteFact) (Fact.commandOf fact))
    EvidenceEvent evidence -> command (WriteEvidence (Evidence.commandOf evidence))
    PreservationEvent preservation -> Just (redecidePreservation (knewAll known) preservation following)
    IngestionEvent ingestion -> Just (redecideIngestion (knewCell known) ingestion)
    ReconciliationEvent reconciliation -> Just (redecideReconciliation (knewCell known) reconciliation)
    AssetEvent asset -> Just (redecideAsset (wroteInSame known) asset)
    CounterpartyEvent counterparty -> command (WriteCounterparty (Counterparty.commandOf counterparty))
    OfficeEvent office -> command (WriteOffice (Office.commandOf office))
    JournalTemplateEvent template -> command (WriteJournalTemplate (JournalTemplate.commandOf template))
    ManagementEvent management -> Just (redecideManagement (knewCell known) management)
    ContractEvent contract -> Just (redecideContract (knewCell known) contract)
    DeadlineEvent deadline -> Just (redecideDeadline (knewCell known) deadline)
    TaxpayerEvent taxpayer -> Just (redecideTaxpayer (knewCell known) taxpayer)
    TaxEvent tax -> Just (redecideTax known tax)
    LegalRuleEvent adoption -> command (WriteLegalRules (LegalRule.commandOf adoption))
    TaxReturnEvent taxReturn -> command (WriteTaxReturn (TaxReturn.commandOf taxReturn))
    ProductionProjectEvent production -> command (WriteProductionProject (ProductionProject.commandOf production))
    RoyaltyEvent royalty -> command (WriteRoyalty (Royalty.commandOf royalty))
    LifecycleEvent lifecycle -> command (WriteLifecycle (Lifecycle.commandOf lifecycle))
    AgentEvent agent -> Just (redecideAgent (isRegistered at) (knewAny known) agent)
    ReportEvent report -> Just (redecideReport (knewCell known) report)
    StorageEvent storage -> Just (redecideStorage (knewAny known) storage)
    RedactionEvent (Redaction.OriginalRedacted evidence _ reason today _) ->
        Just (redecideOriginalRedaction (knewAny known) evidence reason today)
    RedactionEvent redaction@(Redaction.ValuesRedacted values reason today) ->
        ( \actual bookState ->
            let
                redactionEvent = RedactionEvent redaction
                context = BookContext.redactionContext bookState
                redactionCommand = Redaction.RedactValues actual reason today
            in
                case Redaction.decideRedaction context redactionCommand (bookRedactions bookState) of
                    Right ([Redaction.ValuesRedacted checked _ _], [])
                        | checked == values -> Right [redactionEvent]
                    Right _ -> Left [BookRedactionError (Redaction.NotRedactable (firstRedactedField values))]
                    Left problems -> Left (map BookRedactionError problems)
        )
            <$> traverse (redactableValue at judged) values
    LabelEvent (Label.LabelAttached name tx) -> Just \state ->
        -- 同じ名前が並行して別の記録に付いたら、どちらも残す。知っていた名前の付け替えは断る
        let
            attached = Label.findLabel name (bookLabels state)
        in
            if not (knewTransaction tx)
                then Left [BookLabelError (Label.UnknownLabelTarget tx)]
                else
                    if not (null attached) && knewAny known (OfLabel name)
                        then Left [BookLabelError (Label.LabelTaken name attached)]
                        else Right [event]
    _ -> Nothing
    where
        command = Just . decideReceived
        reopen i reason = Just \state ->
            bimap (map BookClosingError) (map closingEvent) (Closing.reopenClose i reason (bookClosings state))
