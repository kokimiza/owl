{- | 届いた記録を、それを書いた時点の状態に当てる（eyrie の設計書 3.6・8.4）。

記録されたイベントから元の操作を組み立て直し、記録するときと同じ判断（"Domain.Book" の 'decide'）をやり直して、
同じイベントになることを求める。検証を二重に書かないので、記録できたものを断らず、記録できないものを受け入れない。
並行した記録の扱いで、記録するときの判断と違えるところだけを、ここに書く。

まだ対応していない種類の記録は 'NotJudged' として断る。検証しないまま受け入れない。
-}
module Domain.Book.Step
    ( Standpoint (..)
    , Judged (..)
    , nothingJudged
    , Refusal (..)
    , isCovered
    , step
    )
where

import Control.Monad (foldM, unless)
import Data.Bifunctor (bimap, first)
import Data.Maybe (isJust)

import Domain.Book (BookCommand (..), BookError (..), decide)
import Domain.Book.State
import Domain.Book.Step.Writers
import Domain.Event

import Domain.Book.Account qualified as Account
import Domain.Book.Settings qualified as Settings
import Domain.Period.FiscalYear qualified as Period


-- | 当て終えた状態。
data Judged c = Judged {
    judgedBook :: BookState
    , judgedWriters :: Writers c
    }
    deriving stock (Eq, Show)


nothingJudged :: Judged c
nothingJudged = Judged emptyBookState noWriters


data Refusal
    = NotAllowed [BookError]
    | -- | 判断し直すと、記録と違うイベントになる
      DecidedOtherwise DomainEvent [DomainEvent]
    | -- | 知らずに書いた、同じ範囲への違う書き換え
      OverwritesUnknown Cell
    | NotJudged DomainEvent
    deriving stock (Eq, Show)


-- | 一つの記録のイベントを順に当てる。一つでも断れば、記録の全体を当てない。
step :: Ord c => Standpoint c -> [DomainEvent] -> Judged c -> Either Refusal (Judged c)
step at events judged = foldM (judge at) judged events


judge :: Ord c => Standpoint c -> Judged c -> DomainEvent -> Either Refusal (Judged c)
judge at judged@(Judged book writers) event = do
    decideAgain <- maybe (Left (NotJudged event)) Right (redecided event)
    case claim at event writers of
        Clashes cell -> Left (OverwritesUnknown cell)
        Repeats kept -> Right judged {judgedWriters = kept}
        Writes _ | isAlreadyThere event book -> Right judged
        Writes kept -> do
            again <- first NotAllowed (decideAgain book)
            unless (again == [event]) (Left (DecidedOtherwise event again))
            Right (Judged (applyEvent book event) kept)


{- | 書いた者が知らなくても、同じ記録なら一つにまとめるもの。追記しかできず、書き換えの控えを持たない。

年度は、手で追加した端末と、締めで自動で作った端末が、並行して同じものを作る。
-}
isAlreadyThere :: DomainEvent -> BookState -> Bool
isAlreadyThere event book = case event of
    PeriodEvent (Period.FiscalYearAdded year) -> year `elem` Period.fiscalYears (bookYears book)
    _ -> False


-- | 'step' が判断できる種類の記録か。
isCovered :: DomainEvent -> Bool
isCovered event = isJust (redecided event)


-- | 記録したときの判断をやり直す。対応していない種類なら 'Nothing'。
redecided :: DomainEvent -> Maybe (BookState -> Either [BookError] [DomainEvent])
redecided = \case
    BookEvent (Settings.BookCreated book) -> Just \state ->
        if isJust (bookIdentity state)
            then Left [BookAlreadyCreated]
            else
                bimap
                    (map BookSettingError)
                    (pure . BookEvent)
                    (Settings.createBook (Settings.bookId book) (Settings.bookContents book))
    BookEvent (Settings.BookSettingChanged _ new reason) -> command (ChangeBookSetting new reason)
    AccountEvent event -> command (WriteAccount (Account.commandOf event))
    PeriodEvent event -> command (WritePeriod (Period.commandOf event))
    _ -> Nothing
    where
        command = Just . decide
