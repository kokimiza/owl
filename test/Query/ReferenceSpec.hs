-- | 参照の解決（設計書 6.14.1、FR-VER-001〜003）。
module Query.ReferenceSpec (spec) where

import Data.Foldable (toList)
import Data.Time.Calendar (fromGregorian)
import Data.Time.Clock (UTCTime (..), addUTCTime)
import Data.Time.LocalTime (TimeZone, hoursToTimeZone)
import Test.Hspec

import Data.Text qualified as T
import Data.UUID.Types qualified as UUID

import Domain.Book
import Domain.Closing (CloseTarget (..), ClosingEvent (..), closeSequence, closeTarget)
import Domain.Event (DomainEvent (..))
import Domain.Label (LabelEvent (..), mkLabelName)
import Domain.Period.FiscalYear (FiscalYearId (..), PeriodId (..))
import Domain.Reporting (ReportEvent (..), finalizedId)
import Domain.Shared.Id (Id (..), Kind (KTx), displayId)
import Query.History (RecordedAt (..))
import Query.Reference
import Support.Fixtures (expectRight, lastOf)
import Support.History (History (..), closingHistory)


tokyo :: TimeZone
tokyo = hoursToTimeZone 9


txs :: History -> [(TxHeader, [DomainEvent])]
txs h = [(header, toList events) | (header, events) <- historyTxs h]


-- | 締めの Tx（対象と版）。
closeOf :: History -> CloseTarget -> Integer -> IO TxHeader
closeOf h target version =
    lastOf
        "the close"
        [ header
        | (header, events) <- txs h
        , ClosingEvent closed <- events
        , close <- case closed of
            PeriodClosed c -> [c]
            FiscalYearClosed c -> [c]
            _ -> []
        , closeTarget close == target
        , closeSequence close == version
        ]


-- | ラベルを付けた Tx を履歴の末尾に足す（ラベルは履歴のイベントから読む）。
labelled :: History -> [(T.Text, Id 'KTx)] -> IO [(TxHeader, [DomainEvent])]
labelled h names = do
    tip <- lastOf "a recorded Tx" (map fst (txs h))
    events <-
        traverse
            ( \(name, tx) -> (\n -> LabelEvent (LabelAttached n tx)) <$> expectRight "a label name" (mkLabelName name)
            )
            names
    pure (txs h <> [(tip, events)])


spec :: Spec
spec = describe "FR-VER-001 FR-VER-003 6.14.1 参照の解決" do
    it "resolves a Tx by its display ID and by its full ID" $ do
        h <- closingHistory
        tip <- lastOf "a recorded Tx" (map fst (txs h))
        let
            Id u = txId tip
        resolveReference tokyo (txs h) (displayId (txId tip)) `shouldBe` Right (AtTransaction (txId tip))
        resolveReference tokyo (txs h) (UUID.toText u) `shouldBe` Right (AtTransaction (txId tip))
    it "resolves close/<period> to the Tx of the first close and close/<period>-rN to the Nth" $ do
        h <- closingHistory
        january <- closeOf h (MonthlyPeriod (PeriodId "2027-01")) 1
        year <- closeOf h (AnnualPeriod (FiscalYearId "FY2027")) 1
        resolveReference tokyo (txs h) "close/2027-01" `shouldBe` Right (AtTransaction (txId january))
        resolveReference tokyo (txs h) "close/2027-01-r1" `shouldBe` Right (AtTransaction (txId january))
        resolveReference tokyo (txs h) "close/FY2027" `shouldBe` Right (AtTransaction (txId year))
    it "refuses a close that never happened" $ do
        h <- closingHistory
        resolveReference tokyo (txs h) "close/FY2027-r2"
            `shouldBe` Left (UnknownReference "close/FY2027-r2")
        resolveReference tokyo (txs h) "close/2028-01" `shouldBe` Left (UnknownReference "close/2028-01")
        resolveReference tokyo (txs h) "close/2027-01-r0"
            `shouldBe` Left (MalformedReference "close/2027-01-r0")
    it "resolves report/<RPT> to the Tx that finalized the report" $ do
        h <- closingHistory
        (tx, report) <-
            lastOf
                "a finalized report"
                [ (txId header, finalizedId r) | (header, events) <- txs h, ReportEvent (ReportFinalized r) <- events
                ]
        resolveReference tokyo (txs h) ("report/" <> displayId report) `shouldBe` Right (AtTransaction tx)
    it "resolves a label to the Tx it names" $ do
        h <- closingHistory
        tip <- lastOf "a recorded Tx" (map fst (txs h))
        history <- labelled h [("filed-2027", txId tip)]
        resolveReference tokyo history "filed-2027" `shouldBe` Right (AtTransaction (txId tip))
    it
        "refuses a label attached to different Txs on two branches, and a name that is both a label and a Tx"
        $ do
            h <- closingHistory
            (first, second) <- case map fst (txs h) of
                a : b : _ -> pure (txId a, txId b)
                _ -> expectationFailure "two Txs" *> fail "two Txs"
            branches <- labelled h [("filed-2027", first), ("filed-2027", second)]
            resolveReference tokyo branches "filed-2027"
                `shouldBe` Left (AmbiguousReference "filed-2027" [first, second])
            let
                Id u = second
                suffix = T.takeEnd 8 (T.filter (/= '-') (UUID.toText u))
            both <- labelled h [(suffix, first)]
            resolveReference tokyo both suffix `shouldBe` Left (AmbiguousReference suffix [first, second])
    it "resolves @date-time in the device's time zone, and @date to the end of that day" $ do
        h <- closingHistory
        resolveReference tokyo (txs h) "@2027-03-31T12:00"
            `shouldBe` Right (AtTime (UTCTime (fromGregorian 2027 3 31) (3 * 3600)))
        resolveReference tokyo (txs h) "@2027-03-31"
            `shouldBe` Right (AtTime (addUTCTime (-1e-12) (UTCTime (fromGregorian 2027 3 31) (15 * 3600))))
    it "refuses malformed and unknown references" $ do
        h <- closingHistory
        resolveReference tokyo (txs h) "@yesterday" `shouldBe` Left (MalformedReference "@yesterday")
        resolveReference tokyo (txs h) "report/nothing"
            `shouldBe` Left (MalformedReference "report/nothing")
        resolveReference tokyo (txs h) "no-such-label" `shouldBe` Left (UnknownReference "no-such-label")
        resolveReference tokyo (txs h) "" `shouldBe` Left (MalformedReference "")
