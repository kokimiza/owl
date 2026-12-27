-- | 原文から読み直した値と違う明細の点検（設計書 6.4.4、7 章 CHK-OBS-04）。
module Domain.Book.MisreadStatementSpec (spec) where

import Test.Hspec

import Domain.Book
import Domain.Book.Step
import Domain.Event
import Domain.Ingestion hiding (applyEvent)
import Domain.Shared.Check (CheckStatus (..), checkFindings, checkId, checkStatus)
import Support.AppFixtures (bookCreated)
import Support.Fixtures
import Support.StatementSteps
import Support.Stepping

import Domain.Ingestion.Observation qualified as Row


listed :: BookState -> [(CheckStatus, Int)]
listed state =
    [ (checkStatus c, length (checkFindings c))
    | c <- checkBook emptyCheckInputs state
    , checkId c == "CHK-OBS-04"
    ]


spec :: Spec
spec = describe "CHK-OBS-04 FR-IMP-002 原文と違う値で記録された明細" do
    created <- runIO bookCreated
    base <- runIO (expectRight "profiles" (statementBase created))
    let
        book = judgedBook base
        events = decided base [importing created 1 [rowOf "支払" "1,000" "-200", rowOf "入金" "1,300" "300"]]
        after' = foldl' applyEvent book
        rereading f =
            [ case event of
                IngestionEvent (StatementImported batch rows) ->
                    IngestionEvent
                        (StatementImported batch (map (\r -> r {Row.normalizedRow = f (Row.normalizedRow r)}) rows))
                _ -> event
            | event <- events
            ]
    it "passes when the rows say what was read" $ listed (after' events) `shouldBe` [(Passed, 0)]
    it "lists the rows whose date, amount or balance differs from the original" $ do
        listed (after' (rereading \r -> if rowAmount r == yen 300 then r {rowAmount = yen 900} else r))
            `shouldBe` [(Warning, 1)]
        listed (after' (rereading \r -> r {rowDate = day 2027 2 11})) `shouldBe` [(Warning, 2)]
        listed (after' (rereading \r -> r {rowBalance = Nothing})) `shouldBe` [(Warning, 2)]
    it "does not list a row whose original was erased, which cannot be read again" $ do
        erased <- expectRight "erased" (withWording "REDACTED" (rereading \r -> r {rowAmount = yen 900}))
        listed (after' erased) `shouldBe` [(Passed, 0)]
    it "does not apply to a book without statements" $ listed created `shouldBe` [(NotApplicable, 0)]
