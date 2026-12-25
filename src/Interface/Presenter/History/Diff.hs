{- | 意味的な差分の表示（@owl diff@、設計書 6.14.4）。

B にあって A にない Tx（変更履歴と同じ形）、A にあって B にない Tx、残高の変わった科目、
合計の変わった会計要素を示す。
-}
module Interface.Presenter.History.Diff
    ( presentDiff
    , presentDiffError
    )
where

import Data.Maybe (fromMaybe)
import Data.Text (Text)

import Data.Text qualified as T

import Application.Command.Error (AppError (TransactionRejected))
import Domain.Shared.Id (Id, Kind (KTx))
import Domain.Shared.IdResolution (displayIdAmong)
import Infrastructure.OpenBook (Failure (Refused))
import Interface.Catalog.Cli.History
import Interface.Catalog.Finance.FinanceList (FinanceText (ElementName), financeText)
import Interface.Catalog.Journal.JournalList (groupDigits)
import Interface.Catalog.Language (Language)
import Interface.Presenter.Failure (plainLabels, presentFailure)
import Interface.Presenter.History.Log (LogFormat, formatTx, presentEntry, presentLogError)
import Interface.Presenter.Notice (Notice (..))
import Query.Diff (BalanceChange (..), DiffError (..), ElementChange (..), SemanticDiff (..))
import Query.History (HistoryError (..))


{- | @from@・@to@ は利用者が指定した参照（@to@ がなければ現在）、@asOf@ は集計した会計日。
@known@ は帳簿の全 Tx。
-}
presentDiff :: Language -> LogFormat -> Text -> Maybe Text -> Text -> SemanticDiff -> [Text]
presentDiff lang format from to asOf d =
    say (DiffHeader from (fromMaybe (say DiffNow) to) asOf)
        : if isSame then [say DiffSame] else body
    where
        say = historyText lang
        isSame =
            null (diffAdded d)
                && null (diffMissing d)
                && null (diffBalances d)
                && null (diffElements d)
                && null (diffProfit d)
        body =
            section (DiffAdded (length (diffAdded d))) (concatMap (presentEntry lang format) (diffAdded d))
                <> section
                    (DiffMissing (length (diffMissing d)))
                    (map (say . DiffMissingTx . formatTx format) (diffMissing d))
                <> section DiffBalances (map balance (diffBalances d))
                <> section DiffElements (map element (diffElements d) <> foldMap profit (diffProfit d))
        section title rows = [say title | not (null rows)] <> rows
        balance c =
            say
                ( DiffBalance
                    (changeCode c)
                    (changeName c)
                    (groupDigits (changeBefore c))
                    (groupDigits (changeAfter c))
                )
        profit (before, after) = [say (DiffProfit (groupDigits before) (groupDigits after))]
        element (ElementChange t before after) =
            say (DiffElement (financeText lang (ElementName t)) (groupDigits before) (groupDigits after))


presentDiffError :: Language -> [Id 'KTx] -> DiffError -> Text
presentDiffError lang known = \case
    DiffLog e -> presentLogError lang known e
    DiffHistory (InvalidLineage _) -> historyText lang LineageText
    DiffHistory (UnknownTransaction tx) -> historyText lang (UnknownReferenceText (displayIdAmong known tx))
    DiffHistory (InvalidTransaction e) ->
        historyText
            lang
            ( HistoryFailure
                (T.unwords (noticeLines (presentFailure lang plainLabels (Refused (TransactionRejected e)))))
            )
