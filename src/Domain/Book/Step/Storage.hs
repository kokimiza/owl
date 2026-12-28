-- | 届いた保存先・所在と、原本の抹消の記録の、やり直し（eyrie の設計書 8.4「抹消と、保存義務などの並行」）。
module Domain.Book.Step.Storage
    ( redecideStorage
    , redecideOriginalRedaction
    , redecideValuesRedaction
    )
where

import Data.Bifunctor (bimap)
import Data.List.NonEmpty (NonEmpty)
import Data.Time.Calendar (Day)

import Data.Map.Strict qualified as Map

import Domain.Book (BookError (..))
import Domain.Book.Context (isOriginalRedacted, redactionContext, storageContext)
import Domain.Book.State
import Domain.Book.Step.Writers (Premise (..))
import Domain.Event
import Domain.Evidence (EvidenceId)
import Domain.Preservation (BooksRetention (..))
import Domain.Shared.Id (Id, Kind (KTx))
import Domain.Shared.Reason (Reason)
import Domain.Storage (StorageEvent, commandOf, findLocationsOf, locationId)

import Domain.Redaction qualified as Redaction
import Domain.Storage qualified as Storage


type Redecide = BookState -> Either [BookError] [DomainEvent]


{- | @knewAny@ は、その前提を変えた記録を、書いた人が一つでも知っていたか。

外したことや抹消を知らずに書いた、所在の登録・照合・観測は断らない。起きたことの記録として残し、開ける所在には数えない。
-}
redecideStorage :: (Premise -> Bool) -> StorageEvent -> Redecide
redecideStorage knewAny event state =
    bimap
        (map BookStorageError)
        (map StorageEvent)
        (Storage.decide context (commandOf event) (bookStorage state))
    where
        context =
            (storageContext state) {
                Storage.isOriginalRedacted = \e -> isOriginalRedacted e state && knewAny (OfRedaction e)
                , Storage.hasSeenRemoval = knewAny . OfLocationRemoval
                }


{- | 原本の抹消の宣言。保存義務は今の状態で評価し直し、並行した義務があれば断る。

外す所在は、書いた人が知っていたものだけになる。知らない所在を加えると、届いた順で記録と合わなくなる。
-}
redecideOriginalRedaction :: (Premise -> Bool) -> EvidenceId -> Reason -> Day -> Redecide
redecideOriginalRedaction knewAny evidence reason today state =
    bimap
        (map BookRedactionError)
        (\(redacted, removed) -> map RedactionEvent redacted <> map StorageEvent removed)
        ( Redaction.decideRedaction
            context
            (Redaction.RedactOriginal evidence reason today)
            (bookRedactions state)
        )
    where
        context =
            (redactionContext state) {
                Redaction.hasSeenRedaction = knewAny . OfRedaction
                , Redaction.activeLocationsOf = \e ->
                    [ l
                    | l <- map locationId (findLocationsOf e (bookStorage state))
                    , knewAny (OfLocation l)
                    , not (knewAny (OfLocationRemoval l))
                    ]
                }


{- | 値の抹消の宣言。消す先の記録が帳簿にあり、欄が抹消でき、根拠が欄の性質と合うことを確かめる。

帳簿の記載事項は、保存期間が過ぎた計算が今の状態でも成り立つときだけ受け取る。並行して同じ値を
消した宣言は一つにまとめ、知っていた値を消し直す宣言は断る。
-}
redecideValuesRedaction
    :: (Id 'KTx -> Bool)
    -> (Premise -> Bool)
    -> NonEmpty Redaction.RedactedValue
    -> Reason
    -> Day
    -> Redecide
redecideValuesRedaction knownTx knewAny values reason today state =
    case concatMap judge (foldr (:) [] values) of
        [] -> Right [RedactionEvent (Redaction.ValuesRedacted values reason today)]
        errors -> Left (map BookRedactionError errors)
    where
        judge v =
            [Redaction.ValueTargetUnknown (Redaction.redactedTx v) | not (knownTx (Redaction.redactedTx v))]
                <> [ Redaction.ValueAlreadyRedacted (Redaction.redactedTx v) (Redaction.redactedSlot v)
                   | Redaction.isValueRedacted
                        (Redaction.redactedTx v)
                        (Redaction.redactedSlot v)
                        (bookRedactions state)
                   , knewAny (OfValueRedacted (Redaction.redactedTx v) (Redaction.redactedSlot v))
                   ]
                <> basisErrors v
        basisErrors v = case Map.lookup (Redaction.redactedField v) Redaction.redactableFields of
            Nothing -> [Redaction.NotRedactable (Redaction.redactedField v)]
            Just Redaction.SideNote -> case Redaction.redactedBasis v of
                Redaction.NotBookEntry -> []
                Redaction.BooksRetentionExpired _ -> [Redaction.NotRedactable (Redaction.redactedField v)]
            Just Redaction.BookEntry -> case Redaction.redactedBasis v of
                Redaction.NotBookEntry -> [Redaction.NotRedactable (Redaction.redactedField v)]
                Redaction.BooksRetentionExpired refs ->
                    case Redaction.booksRetentionOn (redactionContext state) today (Redaction.redactedLastDay v) of
                        BooksReleased refs'
                            | refs == refs' -> []
                        retained ->
                            [ Redaction.BooksStillRetained
                                (Redaction.redactedSlot v)
                                (Redaction.redactedLastDay v)
                                retained
                            ]
