-- | 仕訳辞書から下書きの入力への展開。確定はしない（MS8）。
module Domain.Master.JournalTemplate.ExpansionService
    ( expandTemplate
    )
where

import Data.Foldable (toList, traverse_)
import Data.Maybe (fromMaybe, isNothing)
import Data.Text (Text)
import Data.Time.Calendar (Day)

import Data.Map.Strict qualified as Map

import Domain.Ledger.JournalEntry (DraftInput (..), EntryKind (..), LineInput (..), Origin (..))
import Domain.Management.Tags (emptyLineTags)
import Domain.Master.JournalTemplate.Error
import Domain.Master.JournalTemplate.State
import Domain.Master.JournalTemplate.Validation
import Domain.Shared.Money (Positive)
import Domain.Shared.Reason (Reason)
import Domain.Shared.Text (isBlank)
import Domain.Shared.Validation (check, failure, toEither)


{- | 辞書を編集可能な下書きの入力へ展開する（MS8）。

金額は明細番号で上書き・補完する。固定した金額は既定値で、上書きできる。
空欄のままの明細があれば拒否する（下書きの明細には金額が要る）。
摘要は上書きでき、省略すれば辞書の摘要を使う。
ここでは仕訳を作らず、確定もしない。呼び出し側が下書きとして記録し、
転記は利用者の明示的な操作で行う。由来は手入力として残し、辞書 ID には依存しない。
-}
expandTemplate
    :: JournalTemplateContext
    -> Day
    -> Maybe Text
    -> [(Int, Positive)]
    -> Reason
    -> JournalTemplate
    -> Either [JournalTemplateError] DraftInput
expandTemplate context date description amounts reason template =
    toEither $
        DraftInput Regular date chosenDescription lines' (Manual reason) Nothing Nothing
            <$ ( check (isActive template) (JournalTemplateInactive (journalTemplateId template))
                    *> check (not (any isBlank description)) BlankJournalTemplateDescription
                    *> validateReferences context content
                    *> amountProblems
               )
    where
        content = journalTemplateContent template
        chosenDescription = fromMaybe (jtDescription content) description
        numbered = zip [1 ..] (toList (jtLines content))
        given = Map.fromList amounts
        amountOf n line = maybe (tlAmount line) Just (Map.lookup n given)
        lines' =
            [ LineInput
                (tlAccount line)
                (tlSubaccount line)
                (tlSide line)
                amount
                (tlCounterparty line)
                Nothing
                Nothing
                Nothing
                emptyLineTags
            | (n, line) <- numbered
            , Just amount <- [amountOf n line]
            ]
        amountProblems =
            traverse_
                (failure . pure . MissingAmountOnTemplateLine)
                [n | (n, line) <- numbered, isNothing (amountOf n line)]
                *> traverse_
                    (failure . pure . UnknownAmountLine)
                    [n | (n, _) <- amounts, n `notElem` map fst numbered]
                *> traverse_ (failure . pure . DuplicateAmountLine) duplicates
        duplicates =
            Map.keys
                ( Map.filter
                    (> (1 :: Int))
                    (Map.fromListWith (+) [(n, 1) | (n, _) <- amounts])
                )
