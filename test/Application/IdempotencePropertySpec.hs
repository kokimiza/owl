{- | 同じ操作の再実行（設計書 13.3 P-04、INV-008）。

同じ明細の取込・同じ仕訳の転記・同じ月の償却・同じ月の締めを二回実行した状態は、一回実行した状態と等しい。
二回目は拒否されるか記録するものがないとされ、帳簿は一回目の後のまま変わらない。入力（明細の行・月）を変えて確かめる。
-}
module Application.IdempotencePropertySpec (spec) where

import Data.Foldable (foldlM)
import Data.List.NonEmpty (NonEmpty (..))
import Test.Hspec
import Test.QuickCheck

import Data.Text qualified as T

import Application.Command.Asset.RunDepreciation (runDepreciation)
import Application.Command.Closing.ClosePeriod (closePeriod)
import Application.Command.Env (Committed (..))
import Application.Command.Error (AppError (..))
import Application.Command.Ingestion.ImportStatement (importStatement)
import Application.Command.Journal.PostJournal (postJournal)
import Application.Command.Transaction.RecordTransaction (recordTransaction)
import Application.Port.Asset.RunDepreciation (RunDepreciationRequest (..))
import Application.Port.Closing.ClosePeriod (ClosePeriodRequest (..))
import Application.Port.Journal.PostJournal (PostJournalRequest (..))
import Application.Port.Resolve.Input (AckRequest (..))
import Application.Port.Transaction.RecordTransaction
    ( RecordTransactionRequest (..)
    , RecordTransactionResponse (..)
    )
import Domain.Book (BookState, emptyCheckInputs)
import Domain.Book.Account (Side (..))
import Domain.Closing (ClosingError (..))
import Domain.Ingestion (RawRow (..))
import Domain.Shared.Check (checkId)
import Support.AppFixtures

import Domain.Book qualified as Book


-- | 二回目の結果を適用した状態（拒否・記録なしなら一回目の後のまま）。
afterSecond :: BookState -> Either AppError (Committed r) -> BookState
afterSecond first = either (const first) committedState


-- | 二回目が帳簿を変えないこと（拒否か記録なし）。
unchanged :: BookState -> Either AppError (Committed r) -> Property
unchanged first second =
    counterexample (either show (const "the second run was committed") second) $
        afterSecond first second == first
            .&&. either (\case Rejected _ -> True; NothingToRecord -> True; _ -> False) (const False) second


month :: Int -> T.Text
month m = "2027-" <> (if m < 10 then "0" else "") <> T.show m


-- | 承認が必要な検証をドメインに尋ね、すべてに理由を付けて締める（'closedWithAcks' と同じ手順。結果を返す）。
withAcks :: ([AckRequest] -> Either AppError (Committed r)) -> Either AppError (Committed r)
withAcks attempt = case attempt [] of
    Left (Rejected [Book.BookClosingError (Unacknowledged checks)]) ->
        attempt [AckRequest (checkId c) "内容を確認済み" | c <- checks]
    other -> other


-- | 明細の行：日付と金額を変える。
row :: Gen RawRow
row = do
    d <- choose (1, 28 :: Int)
    amount <- chooseInteger (-100_000, 100_000) `suchThat` (/= 0)
    pure (RawRow ["明細", "2027/03/" <> T.justifyRight 2 '0' (T.show d), "1,000,000", T.show amount])


spec :: Spec
spec = describe "P-04 INV-008 同じ操作の再実行" $ do
    it "P-04 FR-IMP-003 importing the same statement twice leaves the state of one import" $
        forAll (listOf1 row) $ \rows -> ioProperty $ do
            s <- profiled
            first <- committedState <$> expectCommitted (importStatement (envOn 3) s (statementRequest rows))
            pure (unchanged first (importStatement (envOn 4) first (statementRequest rows)))
    it "P-04 J6 posting the same journal twice leaves the state of one posting" $
        forAll (chooseInteger (1, 10 ^ (12 :: Int))) $ \n -> ioProperty $ do
            s <- bookCreated
            c <- expectCommitted (recordTransaction (envOn 2) s (purchase {rtLines = purchaseLines n}))
            pure
                ( unchanged
                    (committedState c)
                    ( postJournal
                        (envOn 3)
                        (committedState c)
                        (PostJournalRequest (responseEntry (committedResponse c)) [] Nothing)
                    )
                )
    it "P-04 AS3 FR-AST-005 depreciating the same month twice leaves the state of one run" $
        forAll (choose (3, 12)) $ \m -> ioProperty $ do
            a <- valued
            let
                request = RunDepreciationRequest (month m) (read (T.unpack (month m) <> "-28")) False
            first <- committedState <$> expectCommitted (runDepreciation (envOn 6) (asState a) request)
            pure (unchanged first (runDepreciation (envOn 7) first request))
    it "P-04 FR-CLS-001 closing the same month twice leaves the state of one close" $
        forAll (choose (1, 12)) $ \m -> ioProperty $ do
            created <- bookCreated
            let
                attempt seed k state acks = closePeriod (envOn seed) state (ClosePeriodRequest (month k) acks emptyCheckInputs)
                closeMonth state k = committedState <$> closedWithAcks (attempt (fromIntegral (10 + k)) k state)
            -- 前の月から順に締める（前の月が開いていれば締められない）
            first <- foldlM closeMonth created [1 .. m]
            pure (unchanged first (withAcks (attempt 99 m first)))
    where
        purchaseLines n = simpleLine Debit "1111" n :| [simpleLine Credit "2012" n]
