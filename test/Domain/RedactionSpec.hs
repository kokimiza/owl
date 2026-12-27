-- | 例外的な削除（設計書 9.15, DEC-022・DEC-031, FR-RET-004, E-PRS-002）。
module Domain.RedactionSpec (spec) where

import Data.List.NonEmpty (NonEmpty (..))
import Test.Hspec

import Data.Map.Strict qualified as Map

import Domain.Preservation (BooksRetention (..), ReleaseBlocker (..))
import Domain.Redaction
import Domain.Storage (StorageEvent (..))
import Support.Fixtures (day, mkId, reason)


ctx :: [ReleaseBlocker] -> RedactionContext
ctx blockers =
    RedactionContext {
        artifactOf = \e -> if e == mkId 1 then Just (mkId 50) else Nothing
        , hasSeenRedaction = const True
        , blockersOn = \_ _ -> blockers
        , activeLocationsOf = const [mkId 20, mkId 21]
        , booksRetentionOn = retention
        }
    where
        retention today content
            | content < day 2020 1 1 && today >= day 2030 1 1 = BooksReleased []
            | content < day 2100 1 1 = BooksRetainedUntil (day 2030 1 1)
            | otherwise = BooksRetentionUnknown


spec :: Spec
spec = do
    describe "9.15 FR-RET-004 原本の削除は保存義務を評価し直してから" $ do
        it "E-PRS-002 refuses while an obligation remains and returns no events" $
            decideRedaction
                (ctx [NoObligationEstablished])
                (RedactOriginal (mkId 1) (reason "本人の求め") (day 2040 1 1))
                emptyRedactions
                `shouldBe` Left [ObligationActive [NoObligationEstablished]]
        it "redacts the original and removes every active location in one decision, with the same reason" $
            decideRedaction (ctx []) (RedactOriginal (mkId 1) (reason "期限後") (day 2040 1 1)) emptyRedactions
                `shouldBe` Right
                    ( [OriginalRedacted (mkId 1) (mkId 50) (reason "期限後") (day 2040 1 1) [mkId 20, mkId 21]]
                    ,
                        [ LocationRemoved (mkId 20) (reason "期限後") (day 2040 1 1)
                        , LocationRemoved (mkId 21) (reason "期限後") (day 2040 1 1)
                        ]
                    )
        it "rejects an unknown evidence and a second redaction" $ do
            decideRedaction (ctx []) (RedactOriginal (mkId 2) (reason "x") (day 2040 1 1)) emptyRedactions
                `shouldBe` Left [EvidenceNotFound (mkId 2)]
            let
                redacted = applyEvent emptyRedactions (OriginalRedacted (mkId 1) (mkId 50) (reason "期限後") (day 2040 1 1) [])
            isRedacted (mkId 50) redacted `shouldBe` True
            decideRedaction (ctx []) (RedactOriginal (mkId 1) (reason "x") (day 2040 1 1)) redacted
                `shouldBe` Left [AlreadyRedacted (mkId 1)]
    describe "9.15.3 DEC-031 値の抹消は、帳簿の記載事項なら保存期間が過ぎてから" $ do
        let
            value field lastDay = RedactableValue (mkId 7) 3 0 field lastDay []
            decide today values = decideRedaction (ctx []) (RedactValues values (reason "本人の求め") today) emptyRedactions
            entry = value "description"
        it "erases a side note without waiting, and records that it is not a book entry" $
            decide (day 2026 1 1) (value "liMemo" (day 2025 1 1) :| [])
                `shouldBe` Right
                    (
                        [ ValuesRedacted
                            (RedactedValue (mkId 7) 3 0 "liMemo" (day 2025 1 1) NotBookEntry :| [])
                            (reason "本人の求め")
                            (day 2026 1 1)
                        ]
                    , []
                    )
        it
            "E-PRS-002 refuses a book entry while the books are retained, and when the retention cannot be calculated"
            $ do
                decide (day 2029 12 31) (entry (day 2019 5 1) :| [])
                    `shouldBe` Left [BooksStillRetained 3 (day 2019 5 1) (BooksRetainedUntil (day 2030 1 1))]
                decide (day 2200 1 1) (entry (day 2100 5 1) :| [])
                    `shouldBe` Left [BooksStillRetained 3 (day 2100 5 1) BooksRetentionUnknown]
        it "erases a book entry after the retention of the books, with the rules it relied on" $
            decide (day 2030 1 1) (entry (day 2019 5 1) :| [])
                `shouldBe` Right
                    (
                        [ ValuesRedacted
                            (RedactedValue (mkId 7) 3 0 "description" (day 2019 5 1) (BooksRetentionExpired []) :| [])
                            (reason "本人の求め")
                            (day 2030 1 1)
                        ]
                    , []
                    )
        it "refuses all of them when one is refused, and reports every refusal" $
            decide
                (day 2026 1 1)
                (value "liMemo" (day 2025 1 1) :| [entry (day 2019 5 1), value "amount" (day 2019 1 1)])
                `shouldBe` Left
                    [ BooksStillRetained 3 (day 2019 5 1) (BooksRetainedUntil (day 2030 1 1))
                    , NotRedactable "amount"
                    ]
        it "evaluates the obligation of the evidence that carries the value" $
            decideRedaction
                (ctx [NoObligationEstablished])
                ( RedactValues
                    (RedactableValue (mkId 7) 3 0 "dfIssuer" (day 2019 1 1) [mkId 1] :| [])
                    (reason "x")
                    (day 2040 1 1)
                )
                emptyRedactions
                `shouldBe` Left [ObligationActive [NoObligationEstablished]]
        it "E-RED-002 rejects a value that was already redacted, and leaves the others of the Tx redactable" $ do
            let
                redacted =
                    applyEvent
                        emptyRedactions
                        ( ValuesRedacted
                            (RedactedValue (mkId 7) 3 0 "liMemo" (day 2025 1 1) NotBookEntry :| [])
                            (reason "x")
                            (day 2026 1 1)
                        )
                again slot =
                    decideRedaction
                        (ctx [])
                        ( RedactValues
                            (RedactableValue (mkId 7) slot 0 "liMemo" (day 2025 1 1) [] :| [])
                            (reason "x")
                            (day 2026 1 1)
                        )
                        redacted
            isValueRedacted (mkId 7) 3 redacted `shouldBe` True
            again 3 `shouldBe` Left [ValueAlreadyRedacted (mkId 7) 3]
            again 4 `shouldSatisfy` either (const False) (const True)
        it
            "keeps amounts, dates, identifiers, reasons and the texts that rules match on out of the redactable fields"
            $ [ f
              | f <-
                    [ "amount"
                    , "accountingDate"
                    , "code"
                    , "name"
                    , "reason"
                    , "rcDescriptionContains"
                    , "dfRegistrationNumber"
                    , "storedWaiverReason"
                    ]
              , Map.member f redactableFields
              ]
                `shouldBe` []
