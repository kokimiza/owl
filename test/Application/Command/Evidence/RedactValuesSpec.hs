-- | 記録した自由記述の値の抹消の宣言（設計書 9.15.3、DEC-031、FR-RET-004）。
module Application.Command.Evidence.RedactValuesSpec (spec) where

import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Data.Time.Calendar (Day, addDays, fromGregorian)
import Data.Time.Clock (addUTCTime, nominalDay)
import Test.Hspec

import Application.Command.Env
import Application.Command.Error (AppError (..))
import Application.Command.Evidence.RedactValues
import Application.Command.Journal.CreateDraftJournal (createDraftJournal)
import Application.Port.Evidence.RedactValues
import Application.Port.Journal.CreateDraftJournal (CreateDraftJournalRequest (..))
import Application.Port.Resolve.Error (RequestError (..))
import Domain.Book
import Domain.Event (DomainEvent (..), latestDay)
import Domain.Redaction
import Support.AppFixtures
import Support.Fixtures (lastOf)


spec :: Spec
spec = describe "redactValues" $ do
    it "DEC-031 declares the erasure with its reason and basis, once" $ do
        (history, state, value) <- draftOn (fromGregorian 2027 2 15) "jlMemo"
        c <-
            expectCommitted (redactValues history (envOn 6) state (RedactValuesRequest (value :| []) "本人の求め"))
        responseRedactedValues (committedResponse c) `shouldBe` 1
        case toList (committedEvents c) of
            [RedactionEvent (ValuesRedacted (redacted :| []) _ day)] -> do
                redactedTx redacted `shouldBe` selectedTx value
                redactedBasis redacted `shouldBe` NotBookEntry
                day `shouldBe` envToday (envOn 6)
            other -> expectationFailure (show other)
        redactValues history (envOn 7) (committedState c) (RedactValuesRequest (value :| []) "もう一度")
            `shouldSatisfy` isRejected
    it "requires a reason" $ do
        (history, state, value) <- draftOn (fromGregorian 2027 2 15) "jlMemo"
        requestErrors (redactValues history (envOn 6) state (RedactValuesRequest (value :| []) " "))
            `shouldBe` [EmptyReason "理由"]
    it
        "E-PRS-002 judges a book entry by the last day of every record that touches it, not by its own Tx alone"
        $ do
            (history, state, value) <- draftOn (fromGregorian 2027 2 15) "description"
            let
                judgedDay h = case redactValues h (envOn 6) state (RedactValuesRequest (value :| []) "本人の求め") of
                    Left (Rejected [BookRedactionError (BooksStillRetained _ day _)]) -> Just day
                    _ -> Nothing
                own = judgedDay history
            own `shouldBe` Just (maximum (envToday (envOn 2) : foldMap pure (latestDay (selectedEvent value))))
            -- 同じ記録に触れる後の Tx があれば、その日で評価する
            (header, _) <- lastOf "the history" history
            let
                laterTx =
                    ( header {
                        txId = freshId 9 (envOn 9)
                        , txRecordedAt = addUTCTime (400 * nominalDay) (envRecordedAt (envOn 6))
                        }
                    , [selectedEvent value]
                    )
            judgedDay (history <> [laterTx]) `shouldSatisfy` (> own)
            judgedDay (history <> [laterTx]) `shouldBe` Just (addDays 400 (envToday (envOn 6)))
            -- 履歴に見つからない値は、今日まで使われているものとして評価する
            judgedDay [] `shouldBe` Just (envToday (envOn 6))


-- | 下書きの仕訳を記録した履歴・状態と、その Tx の値（欄の名前を指定）。
draftOn :: Day -> Text -> IO ([(TxHeader, [DomainEvent])], BookState, SelectedValue)
draftOn day field = do
    s <- bookCreated
    c <- expectCommitted (createDraftJournal (envOn 2) s draftRequest {cjDate = day})
    event <- lastOf "the events" (toList (committedEvents c))
    pure
        ( [(committedTx c, toList (committedEvents c))]
        , committedState c
        , SelectedValue (txId (committedTx c)) 0 field (length (committedEvents c) - 1) event
        )
