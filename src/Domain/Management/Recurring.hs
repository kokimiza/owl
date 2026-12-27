-- | 定期取引（設計書 6.24.3、MG8・MG9）。発生日と、その日に適用する金額を自分で答える。
module Domain.Management.Recurring
    ( RecurringTransaction
    , recurringId
    , recurringContent
    , recurringStatus
    , RecurringInput (..)
    , RecurringStatus (..)
    , createRecurring
    , validateRecurring
    , validateAmountChange
    , validateStopping
    , validateOccurrence
    , withAmounts
    , stopped
    , occurrences
    , isOccurrenceDay
    , occurrenceLines
    , plannedAmountOn
    , linesFor
    , hasSeenLines
    , validateOccurrenceBalance
    )
where

import Data.Containers.ListUtils (nubOrd)
import Data.Data (Data)
import Data.Foldable (toList, traverse_)
import Data.List (sortOn, unsnoc)
import Data.List.NonEmpty (NonEmpty)
import Data.Map.Strict (Map)
import Data.Maybe (isNothing)
import Data.Text (Text)
import Data.Time.Calendar (Day)
import GHC.Generics (Generic)

import Data.Map.Strict qualified as Map

import Domain.Contract.Content (ContractId)
import Domain.Ledger.JournalEntry (LineInput (..), inputTotal)
import Domain.Management.Context
import Domain.Management.Error
import Domain.Management.Schedule
import Domain.Management.Tags
import Domain.Master.JournalTemplate
import Domain.Shared.DateRange (DateRange, rangeEnd, rangeStart)
import Domain.Shared.Money (Positive)
import Domain.Shared.Occasion (Occasion (..))
import Domain.Shared.Reason (Reason)
import Domain.Shared.Text (isBlank)
import Domain.Shared.Validation (Validation, check, failure, toEither)

import Domain.Book.Account qualified as Account


data RecurringStatus
    = RecurringActive
    | -- | この日から発生しない（前の日までの発生回は、止めた後も処理できる）
      RecurringInactive Day Reason
    deriving stock (Data, Eq, Generic, Show)


data RecurringInput = RecurringInput {
    riDescription :: Text
    , riTemplate :: Either JournalTemplateId (NonEmpty TemplateLine)
    , riSchedule :: Schedule
    , riAmounts :: [(Day, [(Int, Positive)])]
    -- ^ 適用開始日 → 明細番号ごとの金額（履歴）
    , riStartsOn :: Day
    , riEndsOn :: Maybe Day
    , riContract :: Maybe ContractId
    -- ^ この取引が払う契約。同じ支払いを、契約の予定と二重に数えないために結び付ける（PS8）
    }
    deriving stock (Data, Eq, Generic, Show)


data RecurringTransaction = RecurringTransaction {
    recurringId :: RecurringId
    , recurringContent :: RecurringInput
    , recurringStatus :: RecurringStatus
    }
    deriving stock (Data, Eq, Generic, Show)


createRecurring :: RecurringId -> RecurringInput -> RecurringTransaction
createRecurring i input = RecurringTransaction i input RecurringActive


-- | 適用開始日の金額を足す。同じ日のものがあれば置き換える。
withAmounts :: Day -> [(Int, Positive)] -> RecurringTransaction -> RecurringTransaction
withAmounts from amounts rec =
    rec {recurringContent = input {riAmounts = sortOn fst ((from, amounts) : others)}}
    where
        input = recurringContent rec
        others = filter ((/= from) . fst) (riAmounts input)


stopped :: Day -> Reason -> RecurringTransaction -> RecurringTransaction
stopped on reason rec = rec {recurringStatus = RecurringInactive on reason}


validateRecurring :: ManagementContext -> RecurringTransaction -> Validation [ManagementError] ()
validateRecurring ctx rec =
    check (not (isBlank (riDescription input))) BlankRecurringDescription
        *> check (all (riStartsOn input <=) (riEndsOn input)) InvalidRecurringDates
        *> check (isValidSchedule (riSchedule input)) InvalidSchedule
        *> validateAmounts ctx input
        *> case riTemplate input of
            Left template ->
                check
                    (not (null (findJournalTemplate template (managementTemplates ctx))))
                    (TemplateUnavailable template)
            Right lines' ->
                check (all (`elem` fmap tlSide lines') [Account.Debit, Account.Credit]) RecurringOneSided
    where
        input = recurringContent rec


validateAmountChange
    :: ManagementContext
    -> Day
    -> [(Int, Positive)]
    -> RecurringTransaction
    -> Validation [ManagementError] ()
validateAmountChange ctx from amounts =
    validateAmounts ctx . recurringContent . withAmounts from amounts


validateStopping :: RecurringTransaction -> Validation [ManagementError] ()
validateStopping rec =
    check (recurringStatus rec == RecurringActive) (RecurringAlreadyStopped (recurringId rec))


{- | 金額が決まっていない明細があれば、貸借は下書きのときに確かめる。書いた人の知らないうちに仕訳辞書が変わっていれば、
明細と突き合わせずに、番号の重なりだけを確かめる。
-}
validateAmounts :: ManagementContext -> RecurringInput -> Validation [ManagementError] ()
validateAmounts ctx input
    | not (hasSeenLines ctx input) = validateDistinctNumbers amounts
    | otherwise = validateLineNumbers templates input amounts *> validateBalances
    where
        templates = managementTemplates ctx
        amounts = map snd (riAmounts input)
        validateBalances =
            traverse_
                (failure . pure . RecurringAmountsUnbalanced)
                [ from
                | from <- nubOrd (riStartsOn input : map fst (riAmounts input))
                , Right lines' <- [linesOn templates input from Map.empty]
                , not (isBalanced lines')
                ]


-- | 書いた人が、今の型の明細を知っていたか。自分で明細を持つ定期取引の型は変わらない。
hasSeenLines :: ManagementContext -> RecurringInput -> Bool
hasSeenLines ctx = either (hasSeenTemplate ctx) (const True) . riTemplate


-- | 金額を渡した明細の番号が、型の明細にあり、一度の指定で重ならないこと。
validateLineNumbers
    :: JournalTemplateState -> RecurringInput -> [[(Int, Positive)]] -> Validation [ManagementError] ()
validateLineNumbers templates input amounts =
    traverse_
        (failure . pure . RecurringLineUnknown)
        (nubOrd [n | (n, _) <- concat amounts, n < 1 || n > count])
        *> validateDistinctNumbers amounts
    where
        count = either (const 0) length (templateLinesOf templates input)


-- | 一度の指定で、同じ番号の明細に二つの金額を渡していないこと。
validateDistinctNumbers :: [[(Int, Positive)]] -> Validation [ManagementError] ()
validateDistinctNumbers amounts =
    traverse_
        (failure . pure . RecurringLineDuplicated)
        (nubOrd (concatMap (repeated . map fst) amounts))
    where
        repeated numbers = Map.keys (Map.filter (> 1) (Map.fromListWith (+) [(n, 1 :: Int) | n <- numbers]))


-- | その日が、止める前の発生回か。並行して止めても、受け取った回は断らない（止めた後の回は CHK-RCR-01 が示す）。
validateOccurrence :: Occasion -> Occurrence -> RecurringTransaction -> Either [ManagementError] ()
validateOccurrence occasion occurrence rec = do
    case recurringStatus rec of
        RecurringInactive from _ | occasion == Recording, from <= day -> Left [OccurrenceAfterStop occurrence from]
        _ -> Right ()
    toEither (check (isScheduledDay rec day) (NotOccurrenceDay occurrence))
    where
        day = occurrenceDay occurrence


-- | 期間内の発生回。存在しない日はその月の末日に寄せる。
occurrences :: RecurringTransaction -> DateRange -> [Occurrence]
occurrences rec range =
    [ Occurrence (recurringId rec) day
    | day <- daysWithin (riSchedule (recurringContent rec)) (rangeStart range) (rangeEnd range)
    , isInForce rec day
    ]


-- | その日が発生回か（開始・終了・止めた日の範囲内）。
isOccurrenceDay :: RecurringTransaction -> Day -> Bool
isOccurrenceDay rec day = isScheduledDay rec day && isInForce rec day


-- | 止めなければ発生する日か。
isScheduledDay :: RecurringTransaction -> Day -> Bool
isScheduledDay rec day = day `elem` daysWithin (riSchedule (recurringContent rec)) day day && isWithinTerm rec day


-- | 開始日・終了日・止めた日の範囲の中か。
isInForce :: RecurringTransaction -> Day -> Bool
isInForce rec day =
    isWithinTerm rec day && case recurringStatus rec of
        RecurringActive -> True
        RecurringInactive from _ -> day < from


-- | 開始日から終了日までの間か。
isWithinTerm :: RecurringTransaction -> Day -> Bool
isWithinTerm rec day = riStartsOn input <= day && all (day <=) (riEndsOn input)
    where
        input = recurringContent rec


-- | その日の回の明細。金額の決まっていない明細があれば、その番号を返す。
occurrenceLines
    :: JournalTemplateState -> RecurringTransaction -> Day -> Either [ManagementError] [LineInput]
occurrenceLines templates rec day = linesOn templates (recurringContent rec) day Map.empty


-- | この回だけの金額を明細の番号ごとに渡した明細（履歴は変えない）。貸借が合わなければ拒否する。
linesFor
    :: JournalTemplateState
    -> RecurringTransaction
    -> Day
    -> [(Int, Positive)]
    -> Either [ManagementError] [LineInput]
linesFor templates rec day given = do
    toEither (validateLineNumbers templates input [given])
    linesOn templates input day (Map.fromList given) >>= validateOccurrenceBalance day
    where
        input = recurringContent rec


-- | その日に発生したときの額（借方の合計）。金額の決まっていない明細があれば 'Nothing'。
plannedAmountOn :: JournalTemplateState -> RecurringTransaction -> Day -> Maybe Integer
plannedAmountOn templates rec =
    either (const Nothing) (Just . inputTotal Account.Debit) . occurrenceLines templates rec


-- | その日の回の明細の、借方と貸方が合うか。
validateOccurrenceBalance :: Day -> [LineInput] -> Either [ManagementError] [LineInput]
validateOccurrenceBalance day lines'
    | isBalanced lines' = Right lines'
    | otherwise = Left [RecurringAmountsUnbalanced day]


isBalanced :: [LineInput] -> Bool
isBalanced lines' = inputTotal Account.Debit lines' == inputTotal Account.Credit lines'


templateLinesOf :: JournalTemplateState -> RecurringInput -> Either [ManagementError] [TemplateLine]
templateLinesOf templates input = case riTemplate input of
    Right lines' -> Right (toList lines')
    Left i -> case findJournalTemplate i templates of
        Just template
            | isNothing (findJournalTemplateProblem templates i) ->
                Right (toList (jtLines (journalTemplateContent template)))
        _ -> Left [TemplateUnavailable i]


-- | この回だけの金額、適用開始日ごとの金額、型の金額の順に使う。
linesOn
    :: JournalTemplateState
    -> RecurringInput
    -> Day
    -> Map Int Positive
    -> Either [ManagementError] [LineInput]
linesOn templates input day given = do
    numbered <- zip [1 ..] <$> templateLinesOf templates input
    let
        overrides = given <> amountsAt input day
        priced = [(n, line, maybe (tlAmount line) Just (Map.lookup n overrides)) | (n, line) <- numbered]
    case [MissingTemplateAmount n | (n, _, Nothing) <- priced] of
        [] -> Right [toLine line amount | (_, line, Just amount) <- priced]
        missing -> Left missing
    where
        toLine line amount =
            LineInput {
                liAccount = tlAccount line
                , liSubaccount = tlSubaccount line
                , liSide = tlSide line
                , liAmount = amount
                , liCounterparty = tlCounterparty line
                , liDueDate = Nothing
                , liMemo = Nothing
                , liResource = Nothing
                , liTags = emptyLineTags
                }


-- | 発生日に適用される金額の上書き（適用開始日がその日以前で最も新しい履歴）。
amountsAt :: RecurringInput -> Day -> Map Int Positive
amountsAt input day =
    foldMap (Map.fromList . snd . snd) (unsnoc (filter ((<= day) . fst) (sortOn fst (riAmounts input))))
