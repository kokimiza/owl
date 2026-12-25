-- | 報告の確定・交付・修正の構文。
module Interface.Cli.Operation.Report
    ( reportOperation
    , amendReportOperation
    )
where

import Data.List.NonEmpty qualified as NE
import Data.Text qualified as T

import Application.Port.Reporting.AmendReport (AmendReportRequest (..), AmendmentRequest (..))
import Application.Port.Reporting.ApproveReport (ApproveReportRequest (..))
import Application.Port.Reporting.FinalizeReport
    ( FinalizeReportRequest (..)
    , ReportRangeRequest (..)
    )
import Application.Port.Reporting.IssueReport (IssueReportRequest (..))
import Domain.Reporting (Issuance (..), IssueChannel (..), ReportBasis (..), ReportKind (..))
import Interface.Cli.Args
import Interface.Cli.Operation.Type
import Interface.Cli.Operation.Word


-- | @owl report finalize tb|bs|pl (--as-of <日> | --from <日> --to <日>)@ / @approve@ / @issue@（FR-RPT-*）
reportOperation :: [String] -> Maybe (FilePath, Operation)
reportOperation args = do
    (book, a) <-
        parsed
            ["--include-drafts"]
            ["--note"]
            ["--as-of", "--from", "--to", "--title", "--date", "--channel", "--recipient", "--ref"]
            args
    fmap (book,) $ case positional a of
        ["finalize", kind] -> do
            k <- lookup kind [("tb", TrialBalance), ("bs", BalanceSheet), ("pl", IncomeStatement)]
            range <- case (day "--as-of" a, day "--from" a, day "--to" a) of
                (Just on, Nothing, Nothing) -> Just (AsOf on)
                (Nothing, Just from, Just to) -> Just (Between from to)
                _ -> Nothing
            let
                basis = if flag "--include-drafts" a then IncludingDrafts else PostedOnly
            pure
                ( OnReport
                    (FinalizeReportOp (FinalizeReportRequest k range basis (text "--title" a) (many "--note" a) Nothing))
                )
        ["approve", report] -> OnReport . ApproveReportOp . ApproveReportRequest (T.pack report) <$> day "--date" a
        ["issue", report] -> do
            channel <-
                lookup "--channel" (valued a)
                    >>= (`lookup` [("publication", Publication), ("submission", Submission), ("delivery", Delivery)])
            issuance <-
                Issuance
                    <$> day "--date" a
                    <*> pure channel
                    <*> required "--recipient" a
                    <*> pure (text "--ref" a)
                    <*> pure (text "--note" a)
            pure (OnReport (IssueReportOp (IssueReportRequest (T.pack report) issuance)))
        _ -> Nothing


{- | @owl report restate <RPT> --decision DEC… | retro <RPT> --policy NAME\@V --decision DEC… | reclassify <RPT> --reason R@
@[--title T] [--note N]…@（交付済みの報告の修正、FR-RPT-*）
-}
amendReportOperation :: [String] -> Maybe (FilePath, Operation)
amendReportOperation args = do
    (book, a) <- parsed [] ["--decision", "--note"] ["--policy", "--reason", "--title"] args
    let
        decisions = NE.nonEmpty (many "--decision" a)
    (report, amendment) <- case positional a of
        ["restate", report] -> (report,) . RestateWith <$> decisions
        ["retro", report] -> do
            (name, version) <- text "--policy" a >>= policyVersionOf
            (report,) . ApplyRetrospectively name version <$> decisions
        ["reclassify", report] -> (report,) . ReclassifyBecause <$> required "--reason" a
        _ -> Nothing
    pure
        ( book
        , OnReport
            (AmendReportOp (AmendReportRequest (T.pack report) amendment (text "--title" a) (many "--note" a)))
        )
