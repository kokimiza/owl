{- | 帳簿のモデルベース性質テスト（設計書 13.3 P-06・P-08・P-11）。

購入（未払金）・支払・消込・取消を、妥当なものと不正なもの（零・負・巨大な金額、会計年度外の日付、
存在しない参照、過剰な消込）を混ぜて生成し、ユースケースを通して順に適用する。受理された操作の後は毎回、
第 7 章の CHK-INT-*（補助元帳と元帳の一致 CHK-INT-09 を含む）と CHK-MST-* がすべて成り立つことを確かめ、
最後に、判断から生成した仕訳と事実が双方向に辿れることを確かめる。
-}
module Application.BookPropertySpec (spec) where

import Data.Foldable (foldlM)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Set (Set)
import Data.Text (Text)
import Data.Time.Calendar (Day, fromGregorian)
import Data.Word (Word64)
import Test.Hspec
import Test.QuickCheck

import Data.Set qualified as Set
import Data.Text qualified as T

import Application.Command.Clearing.RecordClearing (recordClearing)
import Application.Command.Env (Committed (..))
import Application.Command.Error (AppError)
import Application.Command.Journal.ReverseJournal (reverseJournal)
import Application.Command.Transaction.RecordTransaction (recordTransaction)
import Application.Port.Clearing.RecordClearing
import Application.Port.Journal.ReverseJournal (ReverseJournalRequest (..))
import Application.Port.Resolve.Reference (displayEntryIn, resolveEntry, resolveFact)
import Application.Port.Transaction.RecordTransaction
import Domain.Book (BookState, bookLedger, checkBook, emptyCheckInputs)
import Domain.Book.Account (Side (..))
import Domain.Fact (FactId)
import Domain.Ledger.Journal (EntryId)
import Domain.Shared.Check (CheckResult (..), CheckStatus (..))
import Domain.Shared.Ref (EntityRef (..))
import Query.Traceability
import Support.AppFixtures (bookCreated, envOn, payment, purchase, simpleLine)

import Domain.Book qualified as Book


-- | 生成する操作。番号は、それまでに記録した仕訳の一覧の位置（範囲外は存在しない参照になる）。
data Op
    = Buy Integer Day
    | Pay Integer Day
    | Settle Int Int Integer Day
    | Undo Int Bool Day
    deriving stock Show


-- | 適用の途中の状態：帳簿・記録した購入と支払の仕訳と、その事実・受理と拒否の数。
data Model = Model {
    modelState :: BookState
    , modelBuys :: [EntryId]
    , modelPays :: [EntryId]
    , modelJournals :: [(EntryId, FactId)]
    , modelAccepted :: Set Text
    , modelRejected :: Int
    , modelBroken :: [(Op, [CheckResult])]
    }


amount :: Gen Integer
amount =
    frequency
        [ (6, chooseInteger (1, 200_000))
        , (1, pure 0)
        , (1, negate <$> chooseInteger (1, 1000))
        , (1, chooseInteger (2 ^ (63 :: Int), 2 ^ (70 :: Int)))
        ]


-- | 会計年度（2027 年）の中の日付が多く、前後の年も混ぜる。
date :: Gen Day
date =
    frequency
        [ (8, fromGregorian 2027 <$> choose (1, 12) <*> choose (1, 28))
        , (1, fromGregorian 2026 12 <$> choose (1, 31))
        , (1, fromGregorian 2028 1 <$> choose (1, 31))
        ]


position :: Gen Int
position = frequency [(6, choose (0, 2)), (1, choose (3, 30))]


-- | 消込の金額：多くは残高の範囲内、一部は過剰・不正。
settled :: Gen Integer
settled = frequency [(5, chooseInteger (1, 30_000)), (1, amount)]


-- | 消込の日付：多くは記録した取引より後（年末）。
late :: Gen Day
late = frequency [(5, fromGregorian 2027 12 <$> choose (1, 31)), (1, date)]


op :: Gen Op
op =
    frequency
        [ (3, Buy <$> amount <*> date)
        , (3, Pay <$> amount <*> date)
        , (3, Settle <$> position <*> position <*> settled <*> late)
        , (2, Undo <$> position <*> arbitrary <*> date)
        ]


-- | 一覧の位置の仕訳を、今の帳簿で一意な表示形式にする（範囲外は存在しない参照）。
entryAt :: BookState -> [EntryId] -> Int -> Text
entryAt state entries n = case drop n entries of
    e : _ -> displayEntryIn (bookLedger state) e
    [] -> "ZZZZZZZZ"


-- | 受理された操作の後に成り立つべき検証（CHK-INT-*・CHK-MST-*）のうち、成り立たないもの。
violations :: BookState -> [CheckResult]
violations state =
    [ r
    | r <- checkBook emptyCheckInputs state
    , any (`T.isPrefixOf` checkId r) ["CHK-INT", "CHK-MST"]
    , checkStatus r `notElem` [Passed, NotApplicable, NotChecked]
    ]


step :: Model -> (Word64, Op) -> IO Model
step model (seed, o) = case o of
    Buy n d ->
        recorded
            True
            (recordTransaction env state (purchase {rtDate = d, rtLines = lines' "1111" "2012" n}))
    Pay n d ->
        recorded
            False
            (recordTransaction env state (payment {rtDate = d, rtLines = lines' "2012" "1012" n}))
    Settle i j n d ->
        outcome "clearing" $
            recordClearing
                env
                state
                ( ClearingRequest
                    "2012"
                    d
                    [ AllocationRequest
                        (entryAt state (modelBuys model) i <> "/2")
                        (entryAt state (modelPays model) j <> "/1")
                        n
                    ]
                    Nothing
                )
    Undo i cancel d ->
        outcome "reversal" $
            reverseJournal
                env
                state
                (ReverseJournalRequest (entryAt state (map fst (modelJournals model)) i) d "誤りの取消" cancel)
    where
        env = envOn seed
        state = modelState model
        lines' debit credit n = simpleLine Debit debit n :| [simpleLine Credit credit n]
        outcome :: Text -> Either AppError (Committed r) -> IO Model
        outcome kind = \case
            Left _ -> pure model {modelRejected = modelRejected model + 1}
            Right c -> pure (accept kind (committedState c))
        accept kind next =
            model {
                modelState = next
                , modelAccepted = Set.insert kind (modelAccepted model)
                , modelBroken =
                    modelBroken model
                        <> [ (o, broken)
                           | let
                                broken = violations next
                           , not (null broken)
                           ]
                }
        recorded isBuy = \case
            Left _ -> pure model {modelRejected = modelRejected model + 1}
            Right c -> do
                let
                    next = committedState c
                    response = committedResponse c
                case (,)
                    <$> resolveEntry (bookLedger next) (responseEntry response)
                    <*> resolveFact (Book.bookFacts next) (responseFact response) of
                    Left _ -> pure (accept "unresolved" next)
                    Right (entry, fact) ->
                        pure
                            (accept (if isBuy then "purchase" else "payment") next) {
                                modelBuys = modelBuys model <> [entry | isBuy]
                                , modelPays = modelPays model <> [entry | not isBuy]
                                , modelJournals = modelJournals model <> [(entry, fact)]
                                }


-- | 根から辿れるノード（既出への参照を含む）。
reached :: Direction -> NodeRef -> TraceProjection -> Set NodeRef
reached direction root projection =
    case explore
        (defaultGraphQuery root) {graphDirection = direction, graphDepth = 12, graphLimitPerNode = 500}
        projection of
        Left _ -> Set.empty
        Right tree -> nodes tree
    where
        nodes = \case
            TraceNode summary children -> Set.insert (summaryRef summary) (foldMap (nodes . snd) children)
            SeenAbove ref -> Set.singleton ref
            Truncated _ -> Set.empty


-- | 先頭に妥当な購入と支払を置き（消込・取消の対象を作る）、その後に任意の操作を続ける。
operations :: Int -> Gen [Op]
operations n = do
    buy <- Buy <$> chooseInteger (50_000, 200_000) <*> (fromGregorian 2027 1 <$> choose (1, 28))
    pay <- Pay <$> chooseInteger (50_000, 200_000) <*> (fromGregorian 2027 2 <$> choose (1, 28))
    rest <- resize n (listOf op)
    pure (buy : pay : rest)


run :: [Op] -> IO Model
run planned = do
    start <- bookCreated
    foldlM step (Model start [] [] [] Set.empty 0 []) (zip [10 ..] planned)


spec :: Spec
spec = describe "P-06 NFR-ACC-001 21.2 任意の操作列の後も検証がすべて成り立つ" $ do
    it
        "P-06 P-08 FR-OPN-008 after every accepted purchase, payment, clearing and reversal, CHK-INT-* (incl. CHK-INT-09) and CHK-MST-* pass"
        $ checkCoverage
        $ forAll (operations 12)
        $ \generated -> ioProperty $ do
            model <- run generated
            let
                accepted = modelAccepted model
            pure
                $ cover 10 ("clearing" `Set.member` accepted) "a clearing was accepted"
                $ cover 20 ("reversal" `Set.member` accepted) "a reversal was accepted"
                $ cover 50 (modelRejected model > 0) "an operation was rejected"
                $ counterexample (show (modelBroken model)) (null (modelBroken model))
    it
        "P-11 INV-010 FR-TRC-004 every journal generated from a decision reaches its fact upstream, and the fact reaches the journal downstream"
        $ checkCoverage
        $ forAll (operations 8)
        $ \generated -> ioProperty $ do
            model <- run generated
            let
                projection = projectTraceState (modelState model)
                checks =
                    [ (journal, fact, factNode `Set.member` up, journalNode `Set.member` down)
                    | (journal, fact) <- modelJournals model
                    , let
                        journalNode = EntityNode (RefJournal journal)
                        factNode = EntityNode (RefFact fact)
                        up = reached Upstream journalNode projection
                        down = reached Downstream factNode projection
                    ]
            pure
                $ cover 50 (not (null checks)) "a journal was generated from a decision"
                $ counterexample (show [(j, f, u, d) | (j, f, u, d) <- checks, not (u && d)])
                $ all (\(_, _, u, d) -> u && d) checks
