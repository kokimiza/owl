{- | 確定できる下書き仕訳の一括確定（設計書 11.2 の @owl post --all-valid@）。

確定してよいかの判断は、一件ずつの転記と同じくドメインが行う。会計日の順に、前の仕訳を確定した状態で判断し、
拒否された下書きは残す。重複の疑いの承認（FR-JNL-*）が要るものは、承認なしなので残る。
一件も確定できなければ記録せず、拒否の理由を示す。
-}
module Application.Command.Journal.PostValidDrafts
    ( postValidDrafts
    )
where

import Data.List (sortOn)
import Data.List.NonEmpty (nonEmpty)

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Application.Port.Journal.PostValidDrafts
import Application.Port.Resolve.Reference (displayEntryIn)
import Domain.Book
    ( BookCommand (..)
    , BookState
    , applyEvent
    , bookLedger
    , bookYears
    , decide
    )
import Domain.Ledger.JournalEntry (accountingDate, entryId, findDraftEntries)
import Domain.Period.FiscalYear (PeriodId (..), PeriodLookupResult (..), findPeriod)

import Domain.Ledger.Journal qualified as Journal


postValidDrafts
    :: CommandEnv
    -> BookState
    -> PostValidDraftsRequest
    -> Either AppError (Committed PostValidDraftsResponse)
postValidDrafts env state (PostValidDraftsRequest period) = do
    commands <-
        maybe
            (Left (if null refused then NothingToRecord else Rejected refused))
            Right
            (nonEmpty (map post posted))
    committed <- commitCommands env state commands
    pure $
        respond committed $ \after ->
            PostValidDraftsResponse
                (map (displayEntryIn (bookLedger after)) posted)
                (map (displayEntryIn (bookLedger after)) remaining)
    where
        drafts =
            [ entryId entry
            | entry <- sortOn (\e -> (accountingDate e, entryId e)) (findDraftEntries (bookLedger state))
            , all (within (accountingDate entry)) period
            ]
        within day wanted = case findPeriod mempty day (bookYears state) of
            InPeriod (PeriodId p) _ -> p == wanted
            NoFiscalYear -> False
        post entry = WriteJournal (Journal.Post entry [])
        (_, postedReversed, remainingReversed, refused) = foldl' step (state, [], [], []) drafts
        (posted, remaining) = (reverse postedReversed, reverse remainingReversed)
        step (provisional, done, left, errors) entry = case decide (post entry) provisional of
            Right events -> (foldl' applyEvent provisional events, entry : done, left, errors)
            Left problems -> (provisional, done, entry : left, errors <> problems)
