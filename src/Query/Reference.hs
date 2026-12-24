{- | 参照の解決（設計書 6.14.1）。参照を Tx DAG 上の「Tx とその祖先の集合」か記録日時に解決する。

受け付ける参照：@TX-…@ などの Tx の識別子、利用者のラベル、@close/2027-01@・@close/2027-01-r2@・@close/FY2027@
（締めの Tx。版を省けば最初の締め、@-rN@ は N 回目の締め）、@report/RPT-…@（確定報告を記録した Tx）、
@\@2027-03-31T12:00@・@\@2027-03-31@（端末の時間帯で読み、その日時までに記録された Tx。日付だけならその日の終わり）。
一意に定まらない参照（別の系列で同じラベルが付いた、ラベルと Tx の識別子の両方に当たる、など）は拒否する。
-}
module Query.Reference
    ( ReferenceError (..)
    , resolveReference
    )
where

import Control.Applicative ((<|>))
import Data.Containers.ListUtils (nubOrd)
import Data.Text (Text)
import Data.Time.Calendar (Day, addDays)
import Data.Time.Clock (addUTCTime)
import Data.Time.Format (defaultTimeLocale, parseTimeM)
import Data.Time.LocalTime (LocalTime (..), TimeZone, localTimeToUTC, midnight)

import Data.Text qualified as T
import Data.Text.Read qualified as T

import Domain.Book
import Domain.Closing (CloseTarget (..), ClosingEvent (..), closeSequence, closeTarget)
import Domain.Event (DomainEvent (..))
import Domain.Label (emptyLabels, findLabel, mkLabelName)
import Domain.Period.FiscalYear (FiscalYearId (..), PeriodId (..))
import Domain.Reporting (ReportEvent (..), finalizedId)
import Domain.Shared.Id (Id, Kind (KTx))
import Domain.Shared.IdResolution (ResolutionResult (..), resolveId)
import Query.History (RecordedAt (..))

import Domain.Label qualified as Label


data ReferenceError
    = -- | 何も指さない参照
      UnknownReference Text
    | -- | 複数の Tx を指す参照
      AmbiguousReference Text [Id 'KTx]
    | -- | 書式の誤り
      MalformedReference Text
    deriving stock (Eq, Show)


resolveReference
    :: TimeZone -> [(TxHeader, [DomainEvent])] -> Text -> Either ReferenceError RecordedAt
resolveReference zone history raw
    | T.null raw = Left malformed
    | Just at <- T.stripPrefix "@" raw = maybe (Left malformed) (Right . AtTime) (moment at)
    | Just name <- T.stripPrefix "close/" raw = maybe (Left malformed) closeRef (splitVersion name)
    | Just report <- T.stripPrefix "report/" raw = reportRef report
    | otherwise = case nubOrd (byLabel <> byTx) of
        [] | isMalformedName -> Left malformed
        found -> one found
    where
        malformed = MalformedReference raw
        one = \case
            [] -> Left (UnknownReference raw)
            [tx] -> Right (AtTransaction tx)
            many -> Left (AmbiguousReference raw many)
        -- 端末の時間帯の日時、または日付（その日の終わり）
        moment at =
            (localTimeToUTC zone <$> (localAt "%Y-%m-%dT%H:%M" at <|> localAt "%Y-%m-%dT%H:%M:%S" at))
                <|> (endOf <$> dayAt at)
        localAt format = parseTimeM False defaultTimeLocale format . T.unpack :: Text -> Maybe LocalTime
        dayAt = parseTimeM False defaultTimeLocale "%Y-%m-%d" . T.unpack :: Text -> Maybe Day
        endOf d = addUTCTime (-1e-12) (localTimeToUTC zone (LocalTime (addDays 1 d) midnight))
        -- 締めの対象の名前と版（省けば 1）。@-r0@ は書式の誤り
        splitVersion name = case T.breakOnEnd "-r" name of
            (before, digits)
                | not (T.null before) -> case T.decimal digits of
                    Right (version, rest) | T.null rest -> if version >= 1 then Just (T.dropEnd 2 before, version) else Nothing
                    _ -> Just (name, 1)
            _ -> Just (name, 1)
        closeRef (target, version) =
            one
                ( nubOrd
                    [ txId header
                    | (header, events) <- history
                    , ClosingEvent closed <- events
                    , close <- case closed of
                        PeriodClosed c -> [c]
                        FiscalYearClosed c -> [c]
                        _ -> []
                    , targetName (closeTarget close) == target
                    , closeSequence close == version
                    ]
                )
        targetName = \case
            MonthlyPeriod (PeriodId name) -> name
            AnnualPeriod (FiscalYearId name) -> name
        finalized =
            [ (finalizedId r, txId header)
            | (header, events) <- history
            , ReportEvent (ReportFinalized r) <- events
            ]
        reportRef report = case resolveId report (map fst finalized) of
            Resolved r -> one [tx | (r', tx) <- finalized, r' == r]
            Ambiguous rs -> one (nubOrd [tx | (r', tx) <- finalized, r' `elem` rs])
            NotFound -> one []
            _ -> Left malformed
        labels = foldl' Label.applyEvent emptyLabels [e | (_, events) <- history, LabelEvent e <- events]
        byLabel = either (const []) (`findLabel` labels) (mkLabelName raw)
        txResolution = resolveId raw (map (txId . fst) history)
        byTx = case txResolution of
            Resolved tx -> [tx]
            Ambiguous txs -> txs
            _ -> []
        isMalformedName = case (mkLabelName raw, txResolution) of
            (Left _, Malformed) -> True
            (Left _, WrongKind _) -> True
            _ -> False
