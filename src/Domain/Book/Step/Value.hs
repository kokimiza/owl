-- | 書き換えの値と、二つの値が同じかの判断（eyrie の設計書 8.4）。
module Domain.Book.Step.Value
    ( Value
    , overwritten
    , entryFrom
    , isSameAs
    , unite
    , isCreation
    , isEdit
    )
where

import Data.Data (Data)
import Data.Maybe (listToMaybe)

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
import Domain.Decision (DecisionEvent (..), DecisionId)
import Domain.Event (DomainEvent (..))
import Domain.Evidence (EvidenceEvent (..), registeredLike, registrationOf)
import Domain.Ingestion (IngestionEvent (..))
import Domain.Ledger.Journal (JournalEntry, JournalEvent (..), origin, originDecisions)
import Domain.Reconciliation (ReconciliationEvent (..), isSamePair, unitePairs)
import Domain.Redaction.Concealment (isSameButForWording, wordingOf)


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


{- | 同じ書き換えか（eyrie の設計書 8.4）。

- 照合の組は、根拠が違っても同じ相手なら同じとする。
- 同じファイルの証憑の登録は、取得した時刻と登録した人が違っても同じとする。
- OWL が文を作る記録は、文の違いを見ない。人が文を書く記録は、文があれば、いつも違うものとする。
-}
isSameAs :: Value -> Value -> Bool
isSameAs (Value (ReconciliationEvent (ItemsPaired i a)) _ _) (Value (ReconciliationEvent (ItemsPaired j b)) _ _) =
    i == j && isSamePair a b
isSameAs (Value (EvidenceEvent (EvidenceAcquired a)) _ Owl) (Value (EvidenceEvent (EvidenceAcquired b)) _ Owl) =
    isSameButForWording a (registeredLike a b)
isSameAs (Value a with Owl) (Value b with' Owl) = isSameButForWording a b && isSameButForWording with with'
isSameAs a b = a == b && not (isWorded a)


isWorded :: Value -> Bool
isWorded (Value event companion _) =
    not (null (wordingOf event)) || case companion of
        Just (ReplacedBy content) -> contentHasMemo content
        Just (Drafting e) -> not (null (wordingOf e))
        Nothing -> False


-- | 一つにまとめた値。文は、当てた順によらないよう、並べて小さい方を残す（"Domain.Book.State.Wording"）。
unite :: Value -> Value -> Value
unite (Value (ReconciliationEvent (ItemsPaired i a)) companion author) (Value (ReconciliationEvent (ItemsPaired _ b)) _ _) =
    Value (ReconciliationEvent (ItemsPaired i (unitePairs a b))) companion author
unite a@(Value (EvidenceEvent (EvidenceAcquired e)) _ _) b@(Value (EvidenceEvent (EvidenceAcquired e')) _ _)
    | registrationOf e' < registrationOf e = b
    | otherwise = a
unite a@(Value event with _) b@(Value event' with' _)
    | wordingOf (event', with') < wordingOf (event, with) = b
    | otherwise = a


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


-- | 記録を初めて作る書き換えか。同じ記録を作れるのは一度だけ。
isCreation :: Value -> Bool
isCreation (Value event _ _) = case event of
    JournalEvent (JournalDrafted _) -> True
    EvidenceEvent (EvidenceAcquired _) -> True
    IngestionEvent (StatementImported _ _) -> True
    _ -> False


-- | 作った記録の内容を直す書き換えか。
isEdit :: Value -> Bool
isEdit (Value event _ _) = case event of
    JournalEvent (JournalDraftEdited _) -> True
    _ -> False
