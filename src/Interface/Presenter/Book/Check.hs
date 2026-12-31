-- | 帳簿の検査の結果の表示（@owl check@、21.3）：正本の照合と、帳簿の内容の検証（設計書 7）。
module Interface.Presenter.Book.Check (presentCheck) where

import Data.Text qualified as T

import Domain.Shared.Check (checkStatus, isBlocking, requiresAcknowledgement)
import Infrastructure.OpenBook
import Interface.Catalog.Book.Maintenance
import Interface.Catalog.Cli.Originals (checkDiskText, orphanLabelText, singleLocationLines)
import Interface.Catalog.Failure (listSeparator)
import Interface.Catalog.Language (Language)
import Interface.Presenter.Book.Listing.Closing (checkTable)
import Interface.Presenter.Book.Maintenance
    ( Outcome (..)
    , integrityWarnings
    , noticeWarnings
    , storeFailure
    )
import Interface.Presenter.Failure (errorName)
import Interface.Presenter.History.PendingRedaction (pendingLines)
import Interface.Presenter.Notice (Notice (..), Tone (..))
import Query.OriginalPlacesView (singleLocationCount)


presentCheck :: Language -> Either StoreError BookCheck -> Outcome
presentCheck lang = \case
    Left e -> storeFailure lang e
    Right c ->
        let
            report = checkedReport c
            errors =
                [ line
                | problems@(_ : _) <- [reportProblems report]
                , line <- [IntegrityErrors (T.intercalate listSeparator (map errorName problems)), ViewOnly]
                ]
            warnings = concat (integrityWarnings report <> noticeWarnings (checkedNotices c))
            info = [PendingTxs (length (reportPending report)) | not (null (reportPending report))]
            orphanWarnings = case checkedOrphans c of
                Right items -> [T.unwords [orphanLabelText lang, T.show (length items)] | not (null items)]
                Left ObjectMissing -> []
                Left _ -> [checkDiskText lang]
            summary = if checkedTxs c == 0 then NoBookYet else BookChecked (checkedTxs c) (checkedTips c)
            exit
                | failed = 1
                | not (null warnings && null orphanWarnings) || any (requiresAcknowledgement . checkStatus) reviews =
                    3
                | otherwise = 0
            reviews = checkedReviews c
            failed = not (null errors) || any (isBlocking . checkStatus) reviews
            reviewed = if null reviews then [] else checkTable lang (checkedState c) reviews
        in
            Outcome
                ( Notice
                    (if failed then Failed else Succeeded)
                    ( map say (summary : errors <> warnings <> info)
                        <> orphanWarnings
                        <> singleLocationLines lang (singleLocationCount (checkedState c))
                        <> pendingLines lang (checkedState c) (checkedPending c)
                        <> reviewed
                        <> [say CheckLimits]
                    )
                )
                exit
    where
        say = maintenanceText lang
