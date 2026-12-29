-- | 記録を当てる試験の道具（eyrie の設計書 3.7）。並行する二つは、両方の順で当てて比べる。
module Support.Stepping
    ( Record
    , put
    , putAt
    , putAs
    , outcomeAt
    , bookkeeping
    , Outcome (..)
    , outcomeIn
    , ordersOf
    , arrivals
    , decided
    , unjudged
    , replay
    , accountOf
    , parentOf
    , unwrap
    , entryOf
    , posted
    , confirming
    , decisionInput
    , closeMonth
    , recordFact
    , factOf
    , adoptFrom
    , taken
    , notAllowed
    , refusedOtherwise
    , withWording
    )
where

import Control.Monad (foldM)
import Data.Bifunctor (first)
import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (fromMaybe, listToMaybe, mapMaybe)
import Data.Text (Text)
import Data.Time.Calendar (Day)
import Data.Time.Clock (UTCTime)

import Data.Map.Strict qualified as Map

import Domain.Actor.Registry (ActorRole (..), actorId, findAllActors)
import Domain.Authority (Standing (..), Subject (Device, Person, Waiver), permissionsOf)
import Domain.Authority.Carried (Basis (..))
import Domain.Authority.Speaker (Speaker (..), speakerOf)
import Domain.Book
import Domain.Book.Account (AccountId, Side (..), accountId, findAccount, findAccountByCode, parent)
import Domain.Book.Step
import Domain.Event
import Domain.Ledger.Journal (DraftInput (..), EntryId, EntryKind (..), LineInput (..), Origin (..))
import Domain.Management.Tags (emptyLineTags)
import Domain.Membership (MemberRole (Bookkeeper))
import Domain.Shared.Actor (declaredUser)
import Domain.Shared.Check (checkId, checkStatus, requiresAcknowledgement)
import Domain.Shared.Ref (EntityRef (..))
import Infrastructure.Codec (parseStored, toStored)
import Infrastructure.Codec.Redactable (replaceSlots)
import Support.Fixtures

import Domain.AgentActor qualified as Agent
import Domain.Closing qualified as Closing
import Domain.Decision qualified as Decision
import Domain.Fact qualified as Fact
import Domain.Ledger.Journal qualified as Journal
import Domain.Period.FiscalYear qualified as Period
import Domain.Policy qualified as Policy


-- | 番号・知っている番号・イベント。
type Record = (Int, [Int], [DomainEvent])


-- | 本文に人の名前がある記録は、その人が書いたものとする。
put :: Judged Int -> Record -> Either Refusal (Judged Int)
put = putAt checkedNow


putAt :: UTCTime -> Judged Int -> Record -> Either Refusal (Judged Int)
putAt at judged record@(_, _, events) =
    step
        (Standpoint n (`elem` known) who at (bookkeeping n judged) (mkId n))
        events
        judged
    where
        (n, known, _) = record
        who = fromMaybe (SaidToBe "owner") (listToMaybe (foldMap named events))
        named event = case event of
            AgentEvent (Agent.AgentDraftApproved _ human _) -> [RegisteredAs human]
            AgentEvent (Agent.AgentDraftRejected _ human _) -> [RegisteredAs human]
            _ -> mapMaybe speakerOf (actorsIn event)


putAs :: Speaker -> Judged Int -> Record -> Either Refusal (Judged Int)
putAs who judged (n, known, events) =
    step (Standpoint n (`elem` known) who checkedNow (bookkeeping n judged) (mkId n)) events judged


-- | 記帳だけをする端末の権限。承認は任意で、許しをいつも使う。帳簿に登録されている利用者がいる。
bookkeeping :: Ord c => c -> Judged c -> Backing c
bookkeeping name judged =
    Backing
        ( Basis
            (Standing everyone everyone)
            Map.empty
            (Map.fromList [(Enrolled name 0, permissionsOf device), (Enrolled name 1, permissionsOf Waiver)])
            Nothing
            Map.empty
            Map.empty
            Map.empty
        )
        []
    where
        device = Device (mkId 900) Bookkeeper
        everyone = Map.fromList (zip (map (Enrolled name) [0 ..]) (map permissionsOf (device : Waiver : people)))
        people =
            [ Person (actorId a) Owner
            | registry <- toList (bookActors (judgedBook judged))
            , a <- findAllActors registry
            ]


data Outcome = Together | Chosen | DependsOnOrder
    deriving stock (Eq, Show)


{- | 同じ状態で、互いに知らずに書いた二つの記録を、両方の順で当てた結果。どちらかが単独で当たらなければ、理由を返す。
@known@ は、どちらも知っている記録の番号。
-}
outcomeIn :: [Int] -> Judged Int -> [DomainEvent] -> [DomainEvent] -> Either Refusal Outcome
outcomeIn = outcomeAt checkedNow


outcomeAt
    :: UTCTime -> [Int] -> Judged Int -> [DomainEvent] -> [DomainEvent] -> Either Refusal Outcome
outcomeAt at known base x y = do
    afterX <- putAt at base one
    afterY <- putAt at base two
    pure case (putAt at afterX two, putAt at afterY one) of
        (Right a, Right b) -> if a == b then Together else DependsOnOrder
        _ -> Chosen
    where
        one = (101, known, x)
        two = (102, known, y)


-- | 記録の列を順に当てる。
ordersOf :: Judged Int -> [[Record]] -> [Either Refusal (Judged Int)]
ordersOf base = map (foldM put base)


-- | 届きうる順のすべて。知っている記録は、必ず先に届く。
arrivals :: [Record] -> [[Record]]
arrivals [] = [[]]
arrivals records =
    [ record : rest
    | record@(n, known, _) <- records
    , not (any (\(other, _, _) -> other `elem` known) records)
    , rest <- arrivals [other | other@(m, _, _) <- records, m /= n]
    ]


-- | 一台で順に操作したときの記録。
decided :: Judged c -> [BookCommand] -> [DomainEvent]
decided judged = snd . foldl' next (judgedBook judged, [])
    where
        next (state, events) command = case decide command state of
            Right more -> (foldl' applyEvent state more, events <> more)
            Left errors -> error ("fixture: " <> show errors)


-- | まだ判断できない種類の記録を、検証せずに反映した状態。
unjudged :: [DomainEvent] -> Judged c -> Judged c
unjudged events judged = judged {judgedBook = foldl' applyEvent (judgedBook judged) events}


-- | 記録のイベントを当てる。まだ判断できない種類と、前の形の端末・利用者の記録は、検証せずに反映し、そのイベントも返す。
replay
    :: Ord c => Standpoint c -> [DomainEvent] -> Judged c -> Either Refusal ([DomainEvent], Judged c)
replay at events judged
    | event : _ <- filter isPersonnel events = skipping event
    | otherwise = case step at events judged of
        Left (NotJudged event) -> skipping event
        other -> ([],) <$> other
    where
        skipping event = do
            let
                (before', rest) = break (== event) events
            (skipped, reached) <- replay at before' judged
            first ((skipped <>) . (event :)) <$> replay at (drop 1 rest) (unjudged [event] reached)
        isPersonnel = \case
            MembershipEvent _ -> True
            ActorEvent _ -> True
            _ -> False


accountOf :: BookState -> Text -> AccountId
accountOf state text = maybe (error (show text)) accountId (findAccountByCode text (bookChart state))


parentOf :: BookState -> AccountId -> AccountId
parentOf state i = maybe (error "fixture: no parent") id (parent =<< findAccount i (bookChart state))


-- | 試験の出発点になる状態。当たらなければ、理由を示して止める。
unwrap :: Either Refusal a -> a
unwrap = either (error . ("fixture: " <>) . show) id


-- | 借方の科目・貸方の科目・金額の、手入力の仕訳。
entryOf :: Day -> AccountId -> AccountId -> Integer -> DraftInput
entryOf date debit credit amount =
    DraftInput {
        diKind = Regular
        , diDate = date
        , diDescription = "取引"
        , diLines = [line Debit debit, line Credit credit]
        , diOrigin = Manual why
        , diPostingKey = Nothing
        , diReversal = Nothing
        }
    where
        line side account = LineInput account Nothing side (pos amount) Nothing Nothing Nothing Nothing emptyLineTags


-- | 下書きを作って確定する操作。
posted :: EntryId -> DraftInput -> [BookCommand]
posted i input = [WriteJournal (Journal.CreateDraft i input), WriteJournal (Journal.Post i [])]


-- | 事実 50 を費用にする判断の内容。
decisionInput :: Decision.Outcome -> Decision.DecisionInput
decisionInput outcome =
    Decision.DecisionInput {
        Decision.inputSubjects = RefFact (mkId 50) :| []
        , Decision.inputKind = Decision.Recognition
        , Decision.inputTreatment = Policy.Expense
        , Decision.inputOutcome = outcome
        , Decision.inputReason = Just why
        , Decision.inputBasisFacts = []
        , Decision.inputEstimates = []
        , Decision.inputCalculation = Nothing
        , Decision.inputActor = declaredUser "owner"
        , Decision.inputDecidedOn = day 2027 2 20
        , Decision.inputEffectiveOn = day 2027 2 10
        , Decision.inputManual = False
        , Decision.inputChange = Nothing
        , Decision.inputPeriodEffects = []
        , Decision.inputImpracticable = Nothing
        }


-- | 判断を確定し、仕訳の下書きを作る操作。
confirming :: Decision.DecisionId -> EntryId -> BookCommand
confirming decision entry =
    WriteDecision
        ( Decision.ConfirmDecision
            decision
            (Just (Decision.JournalTarget entry Regular "判断の仕訳" False Nothing [] Nothing))
        )


-- | 見つかったものをすべて承認して、月を締める。
closeMonth :: CheckInputs -> Int -> Text -> BookState -> BookCommand
closeMonth inputs n month state =
    WriteClosing inputs (Closing.ClosePeriod (mkId n) (Period.PeriodId month) reports acks)
    where
        reports = Closing.CloseReportIds (mkId (n + 100)) (mkId (n + 200)) (mkId (n + 300))
        acks =
            [ Closing.Ack (checkId found) why
            | Just range <- [Period.findNamedRange month (bookYears state)]
            , found <- readiness inputs range state
            , requiresAcknowledgement (checkStatus found)
            ]


-- | 確定した事実を記録する操作。
recordFact :: Int -> BookCommand
recordFact n =
    WriteFact
        ( Fact.RecordFact
            (Fact.KnowledgeInput (day 2027 2 10) Nothing)
            (mkId n)
            Fact.AsConfirmed
            (Fact.Manual why)
            (factOf 100)
        )


factOf :: Integer -> Fact.FactContent
factOf amount =
    Fact.FactContent
        Fact.Purchase
        (Fact.FactDates (day 2027 2 10) Nothing Nothing Nothing Nothing)
        "購入"
        Nothing
        (yen amount)
        []
        Nothing


-- | 標準の方針の次の版を、その日から採用する操作。
adoptFrom :: Day -> BookCommand
adoptFrom date =
    AdoptPolicy (Policy.AdoptPolicyVersion Policy.defaultPolicyId Policy.defaultPolicyContent date why)


taken, notAllowed, refusedOtherwise :: Either Refusal a -> Bool
taken = either (const False) (const True)
notAllowed = \case Left (NotAllowed _) -> True; _ -> False
refusedOtherwise = \case Left (DecidedOtherwise _ _) -> True; _ -> False


-- | 抹消できる値をすべて、その文に替えた記録。
withWording :: Text -> [DomainEvent] -> Either String [DomainEvent]
withWording text = traverse parseStored . replaceSlots (\_ _ -> text) . map toStored
