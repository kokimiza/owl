{- | 永続化のテストに使う帳簿の履歴。ユースケースを順に実行し、Tx ヘッダとイベントを記録する。

全種類のイベントを少なくとも一度生むことを目的とする（符号化の往復の網羅性。設計書 §8.2 Step 0）。
識別子は Tx ごとに末尾 8 桁が異なるように供給するので、応答の短縮 ID は後の記録と衝突しない。
-}
module Support.History
    ( Recorded
    , History (..)
    , historyEnv
    , Recorder
    , recording
    , commit
    , commitWithAcks
    , richHistory
    , withObligation
    , closingHistory
    )
where

import Control.Monad (void)
import Data.Foldable (for_)
import Data.Maybe (listToMaybe)
import Data.Time.Calendar (fromGregorian)

import Data.Text qualified as T

import Application.Command.Book.CreateBook (createBook)
import Application.Command.Closing.ClosePeriod (closePeriod)
import Application.Command.Closing.CloseYear (closeYear)
import Application.Command.Closing.ReopenClose (reopenClose)
import Application.Command.Compliance.EstablishObligation (establishObligation)
import Application.Command.Env
import Application.Port.Closing.ClosePeriod
import Application.Port.Closing.CloseYear
import Application.Port.Closing.ReopenClose
import Application.Port.Compliance.EstablishObligation
import Application.Port.Resolve.Reference (displayEvidenceIn)
import Domain.Book (BookState, bookEvidence, bookPreservation, emptyCheckInputs)
import Support.AppFixtures (createRequest)
import Support.History.Closing
import Support.History.Compliance
import Support.History.Contract
import Support.History.Evidence
import Support.History.Judgement
import Support.History.Management
import Support.History.Master
import Support.History.Membership
import Support.History.Recorder

import Domain.Preservation qualified as Preservation
import Domain.Taxpayer qualified as Taxpayer


-- | 締め以外のすべての種類のイベントを含む履歴。
richHistory :: IO History
richHistory = recording \r -> do
    supplier <- masterSteps r
    (lease, loan) <- contractSteps r
    judgementSteps r
    (paid, reissued) <- evidenceSteps r supplier lease loan
    closingSteps r paid
    complianceSteps r supplier lease reissued
    managementSteps r
    membershipSteps r


-- | 12 か月と年度の締め、年度の締めの再開を含む履歴（取引はない）。
closingHistory :: IO History
closingHistory = recording \r -> do
    _ <- commit r "create book" \e s -> createBook e s createRequest
    for_ [1 :: Int .. 12] \m -> do
        let
            month = "2027-" <> T.justifyRight 2 '0' (T.show m)
        void $ commitWithAcks r ("close " <> T.unpack month) \acks e s ->
            closePeriod e s (ClosePeriodRequest month acks emptyCheckInputs)
    year <-
        responseYearClose <$> commitWithAcks r "close year" \acks e s ->
            closeYear e s (CloseYearRequest "FY2027" acks emptyCheckInputs)
    _ <- commit r "reopen year" \e s -> reopenClose e s (ReopenCloseRequest year "決算の修正" False)
    pure ()


{- | すべての種類の記録を持つ帳簿に、終えていない保存義務を一つ足す（起算日と仕入税額控除との関係まで記録した、
期限の決まる義務）。
-}
withObligation :: IO (BookState, Preservation.PreservationObligation)
withObligation = do
    state <- historyState <$> richHistory
    known <-
        maybe
            (fail "no obligation in the history")
            pure
            (listToMaybe (Preservation.allObligations (bookPreservation state)))
    let
        input =
            Preservation.ObligationInput
                Preservation.OtherDocuments
                (Just (fromGregorian 2027 3 1))
                (Just True)
                Nothing
        request =
            EstablishObligationRequest
                (displayEvidenceIn (bookEvidence state) (Preservation.obligationEvidence known))
                (Taxpayer.taxPeriodText (Preservation.obligationPeriod known))
                input
    c <- either (fail . show) pure (establishObligation (historyEnv 4000) state request)
    obligation <- maybe (fail "no retention") pure (responseRetention (committedResponse c))
    pure (committedState c, fst obligation)
