{-# LANGUAGE OrPatterns #-}
{-# LANGUAGE PatternSynonyms #-}

-- | 仕訳（集約ルート）。下書きの編集・貸借の検証・反対仕訳を自分で行う。
module Domain.Ledger.JournalEntry.Entry
    ( JournalEntry (..)
    , journalLines
    , lineIds
    , findLine
    , createDraftEntry
    , createAmendment
    , draftEntry
    , validateReversalPlan
    , validateDraft
    , addLine
    , editLine
    , removeLine
    , editHeader
    , existingLine
    , creditTotal
    , debitTotal
    , sideTotal
    , validateBalance
    , isBalanced
    , isCorrective
    , isActive
    , EntryEffect
    , entryEffect
    , hasSameEffect
    , isEntered
    , reproducesOriginal
    , takesBack
    , validateAmendable
    , netEffect
    , reverseEntry
    )
where

import Data.Data (Data)
import Data.List (sort)
import Data.Map.Strict (Map)
import Data.Maybe (isJust)
import Data.Text (Text)
import Data.Time.Calendar (Day)
import GHC.Generics (Generic)

import Data.Map.Strict qualified as Map

import Domain.Book.Account (AccountId, Side (..), SubaccountId, opposite)
import Domain.Ledger.JournalEntry.Error
import Domain.Ledger.JournalEntry.Line
import Domain.Management.Tags (LineTags)
import Domain.Master.Counterparty (CounterpartyId)
import Domain.Shared.Id
import Domain.Shared.Money
import Domain.Shared.Reason


-- 集約ルート ----------------------------------------------------------------

data JournalEntry = JournalEntry {
    entryId :: EntryId
    , entryKind :: EntryKind
    , accountingDate :: Day
    , description :: Text
    , lines_ :: Map Int JournalLine
    , nextLineNo :: Int
    , origin :: Origin
    , postingKey :: Maybe PostingKey
    , entryStatus :: EntryStatus
    , reversedBy :: Maybe EntryId
    , reversalPlan :: Maybe ReversalPlan
    }
    deriving stock (Data, Eq, Generic, Show)


journalLines :: JournalEntry -> [JournalLine]
journalLines = Map.elems . lines_


lineIds :: JournalEntry -> [LineId]
lineIds e = [LineId (entryId e) (lineNo l) | l <- journalLines e]


findLine :: Int -> JournalEntry -> Maybe JournalLine
findLine n = Map.lookup n . lines_


-- | 下書きを作る。種類と由来の整合はエンティティ自身が保証する（J8, J11）。
createDraftEntry :: EntryId -> DraftInput -> Either [JournalError] JournalEntry
createDraftEntry i di = case diOrigin di of
    (CorrectionOf {}; AdjustmentOf {}) -> Left [AmendmentOnlyViaCommand]
    _ -> draftEntry i di


{- | 訂正・差額修正の仕訳を作る（K2, K5）。由来が訂正・差額修正であることは呼び出し側（'Correct'・'Adjust'）が確かめる。
転記はコマンドが同じ判断の中で行う。
-}
createAmendment :: EntryId -> DraftInput -> Either [JournalError] JournalEntry
createAmendment = draftEntry


draftEntry :: EntryId -> DraftInput -> Either [JournalError] JournalEntry
draftEntry i di
    | diKind di == Reversal || isReversalOrigin (diOrigin di) = Left [ReversalOnlyViaReverse]
    | (diKind di == Opening) /= isOpeningOrigin (diOrigin di) = Left [OriginKindMismatch]
    | otherwise =
        validateReversalPlan
            JournalEntry {
                entryId = i
                , entryKind = diKind di
                , accountingDate = diDate di
                , description = diDescription di
                , lines_ = Map.fromList [(n, toLine n li) | (n, li) <- zip [1 ..] (diLines di)]
                , nextLineNo = length (diLines di) + 1
                , origin = diOrigin di
                , postingKey = diPostingKey di
                , entryStatus = Draft
                , reversedBy = Nothing
                , reversalPlan = diReversal di
                }
    where
        isReversalOrigin (ReversalOf _ _) = True
        isReversalOrigin _ = False
        isOpeningOrigin (OpeningBalance _) = True
        isOpeningOrigin _ = False


-- | 期首の取崩しの日は、仕訳の日より後とする（MG12）。
validateReversalPlan :: JournalEntry -> Either [JournalError] JournalEntry
validateReversalPlan e = case reversalPlan e of
    Just plan
        | reverseOn plan <= accountingDate e ->
            Left [ReversalPlanNotAfterEntry (reverseOn plan) (accountingDate e)]
    _ -> Right e


-- | 下書きでなければ拒否する。子への操作はすべてこれを通る（J6）。
validateDraft :: JournalEntry -> Either [JournalError] JournalEntry
validateDraft e
    | entryStatus e == Draft = Right e
    | otherwise = Left [NotDraft (entryId e)]


-- | 明細番号は再利用しない（FR-JNL-012）。
addLine :: LineInput -> JournalEntry -> Either [JournalError] JournalEntry
addLine li e = do
    d <- validateDraft e
    pure
        d {
            lines_ = Map.insert (nextLineNo d) (toLine (nextLineNo d) li) (lines_ d)
            , nextLineNo = nextLineNo d + 1
            }


editLine :: Int -> LineInput -> JournalEntry -> Either [JournalError] JournalEntry
editLine n li e = do
    d <- existingLine n e
    pure d {lines_ = Map.insert n (toLine n li) (lines_ d)}


removeLine :: Int -> JournalEntry -> Either [JournalError] JournalEntry
removeLine n e = do
    d <- existingLine n e
    pure d {lines_ = Map.delete n (lines_ d)}


editHeader :: Day -> Text -> JournalEntry -> Either [JournalError] JournalEntry
editHeader day text e = do
    d <- validateDraft e
    validateReversalPlan d {accountingDate = day, description = text}


existingLine :: Int -> JournalEntry -> Either [JournalError] JournalEntry
existingLine n e = do
    d <- validateDraft e
    if Map.member n (lines_ d) then Right d else Left [LineNotFound (entryId d) n]


debitTotal, creditTotal :: JournalEntry -> Integer
debitTotal = sideTotal Debit
creditTotal = sideTotal Credit


sideTotal :: Side -> JournalEntry -> Integer
sideTotal s e = sum [minor (toMoney (lineAmount l)) | l <- journalLines e, lineSide l == s]


-- | 仕訳が自分自身について満たすべき規則の違反（J1, J2）。
validateBalance :: JournalEntry -> [JournalError]
validateBalance e =
    [NoDebitLine | noDebit]
        <> [NoCreditLine | noCredit]
        <> [ Unbalanced (functionalMoney (debitTotal e)) (functionalMoney (creditTotal e))
           | not noDebit
           , not noCredit
           , debitTotal e /= creditTotal e
           ]
    where
        noDebit = not (any ((== Debit) . lineSide) (journalLines e))
        noCredit = not (any ((== Credit) . lineSide) (journalLines e))


isBalanced :: JournalEntry -> Bool
isBalanced = null . validateBalance


{- | 訂正・取消に関わる仕訳か：ほかの仕訳を取り消す・訂正する・差額を直すもの（6.8.4）と、取り消されたもの。
期首の取崩し（'ScheduledReversalOf'）は誤りを正すものではないので含まない。
-}
isCorrective :: JournalEntry -> Bool
isCorrective e =
    isJust (reversedBy e) || case origin e of
        ReversalOf _ _ -> True
        CorrectionOf {} -> True
        AdjustmentOf _ _ -> True
        _ -> False


-- | 会計上の効果を持つ確定仕訳か（取り消されておらず、反対仕訳でもない）。
isActive :: JournalEntry -> Bool
isActive e = entryStatus e == Posted && reversedBy e == Nothing && entryKind e /= Reversal


-- | 会計日と明細（科目・補助科目・取引先・貸借・金額）の組が同じか。手動仕訳の重複検出に使う（FR-JNL-013）。
hasSameEffect :: JournalEntry -> JournalEntry -> Bool
hasSameEffect a b = entryEffect a == entryEffect b


-- | 会計日と、明細の科目・補助科目・取引先・貸借・金額（順によらない）。
type EntryEffect = (Day, [(AccountId, Maybe SubaccountId, Maybe CounterpartyId, Side, Positive)])


entryEffect :: JournalEntry -> EntryEffect
entryEffect e =
    ( accountingDate e
    , sort
        [ (lineAccount l, lineSubaccount l, lineCounterparty l, lineSide l, lineAmount l)
        | l <- journalLines e
        ]
    )


{- | 利用者が一件ずつ入力した仕訳か（6.8.3）。償却や定期取引のように、何の・いつの分かが転記キーで決まる仕訳は
含めない。判断から作った仕訳は、その判断だけの転記キーしか持たないものを含む。
-}
isEntered :: JournalEntry -> Bool
isEntered e = case origin e of
    Manual _ -> True
    source -> any (\decision -> postingKey e == Just (decisionPostingKey decision)) (originDecisions source)


-- | 元の仕訳の期首の取崩しとして、予定の日に、全明細の貸借を反転しているか（MG12）。摘要・メモ・分類は問わない。
takesBack :: JournalEntry -> JournalEntry -> Bool
takesBack takedown original =
    Just (accountingDate takedown) == (reverseOn <$> reversalPlan original)
        && signature id takedown == signature opposite original
    where
        signature side e =
            sort
                [ (lineAccount l, lineSubaccount l, lineCounterparty l, side (lineSide l), lineAmount l)
                | l <- journalLines e
                ]


-- | 訂正・差額修正の対象にできるか（K1, K3, K6）。対象は確定済みで取り消されていないグループの根。
validateAmendable :: JournalEntry -> Either [JournalError] JournalEntry
validateAmendable e
    | entryStatus e /= Posted = Left [NotPosted (entryId e)]
    | entryKind e == Reversal = Left [CannotReverseReversal (entryId e)]
    | Just x <- reversedBy e = Left [AlreadyReversed (entryId e) x]
    | AdjustmentOf _ _ <- origin e = Left [CannotAmendAdjustment (entryId e)]
    | otherwise = Right e


{- | 仕訳の集まりの正味の効果。科目・補助科目・取引先・期日・資源ごとの借方を正とした合計で、零は除く（K8）。
摘要・メモ・会計日は効果に含めない。
-}
netEffect
    :: [JournalEntry]
    -> Map (AccountId, Maybe SubaccountId, Maybe CounterpartyId, Maybe Day, Maybe (Id 'KResource)) Integer
netEffect entries =
    Map.filter (/= 0) $
        Map.fromListWith
            (+)
            [ ( (lineAccount l, lineSubaccount l, lineCounterparty l, lineDueDate l, lineResource l)
              , signedAmount l
              )
            | e <- entries
            , l <- journalLines e
            ]


{- | この仕訳を取り消す反対仕訳を作る（FR-COR-001, J8, J9）。
日付が元仕訳より前でないことは、2 つの仕訳の関係なので転記時に PostingService が確かめる。
明細番号・科目・補助科目・金額・取引先・期日・メモを保ったまま貸借だけを反転する。
@tagsOf@ は、元の明細の今の割当。転記の後に付け替えられていることがある（J9、MG4）。
-}
reverseEntry
    :: (JournalLine -> LineTags)
    -> EntryId
    -> Day
    -> Reason
    -> JournalEntry
    -> Either [JournalError] JournalEntry
reverseEntry tagsOf new day r e
    | entryStatus e /= Posted = Left [NotPosted (entryId e)]
    | entryKind e == Reversal = Left [CannotReverseReversal (entryId e)]
    | Just x <- reversedBy e = Left [AlreadyReversed (entryId e) x]
    | otherwise =
        Right
            e {
                entryId = new
                , entryKind = Reversal
                , accountingDate = day
                , lines_ = Map.map reverseLine (lines_ e)
                , origin = ReversalOf (entryId e) r
                , postingKey = Nothing
                , entryStatus = Draft
                , reversedBy = Nothing
                , reversalPlan = Nothing
                }
    where
        reverseLine l@(LineView n account subaccount side amount counterparty due memo resource _) =
            JournalLine n account subaccount (opposite side) amount counterparty due memo resource (tagsOf l)


-- | 元の仕訳の明細をそのまま写す仕訳か。後から変えた科目の設定を、写した明細に求めない。
reproducesOriginal :: JournalEntry -> Bool
reproducesOriginal entry = case origin entry of
    ReversalOf _ _ -> True
    ScheduledReversalOf _ -> True
    _ -> False
