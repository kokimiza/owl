{- | 確定できる下書き仕訳の一括確定（設計書 11.2 の @owl post --all-valid@）。

確定してよいかの判断は、一件ずつの転記と同じくドメインが行う。会計日の順に、前の仕訳を確定した状態で判断し、
拒否された下書きは残す。重複の疑いの承認（FR-JNL-*）が要るものは、承認なしなので残る。
一件も確定できなければ記録せず、拒否の理由を示す。
-}
module Application.Command.Journal.PostValidDrafts
    ( postValidDrafts
    )
where

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Application.Port.Journal.PostValidDrafts
import Application.Port.Resolve.Reference (displayEntryIn)
import Domain.Book (BookState, bookLedger)
import Domain.Book.PostingBatch (PostingBatch (..), postableDrafts)


postValidDrafts
    :: CommandEnv
    -> BookState
    -> PostValidDraftsRequest
    -> Either AppError (Committed PostValidDraftsResponse)
postValidDrafts env state (PostValidDraftsRequest period) = do
    commands <- someOf (concatMap snd (remainingDrafts batch)) (postingCommands batch)
    committed <- commitCommands env state commands
    pure $
        respond committed $ \after ->
            PostValidDraftsResponse
                (map (displayEntryIn (bookLedger after)) (postedDrafts batch))
                (map (displayEntryIn (bookLedger after) . fst) (remainingDrafts batch))
    where
        batch = postableDrafts period state
