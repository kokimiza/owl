-- | 予測の検証に使う、過去の日までに記録した分だけの帳簿（FR-MGT-013、設計書 6.24.7.6）。
module Query.ManagementView.Forecast.RecordedSpec (spec) where

import Data.Foldable (toList)
import Data.List (find)
import Data.Maybe (isJust, isNothing)
import Data.Time.Calendar (Day, addDays)
import Data.Time.Clock (UTCTime (..))
import Data.Time.LocalTime (minutesToTimeZone, utc)
import Test.Hspec

import Data.Text qualified as T

import Domain.Book (bookTransactionIds)
import Domain.Book.Account (AccountId, AccountType (..), Side (..))
import Domain.Book.Transaction (TxHeader (..), TxLink (..))
import Domain.Event (DomainEvent)
import Domain.Management.Tags (emptyLineTags)
import Domain.Shared.Id (displayId)
import Query.ManagementView
import Support.Fixtures
    ( day
    , expectJust
    , lastOf
    , mkId
    )
import Support.History (History (..), richHistory)
import Support.ManagementFixtures


type Records = [(TxHeader, [DomainEvent])]


cash, receivable, sales :: AccountId
cash = mkId 1
receivable = mkId 2
sales = mkId 4


accounts :: [DomainEvent]
accounts =
    accountEvents 1 "1011" "現金" Asset False
        <> accountEvents 2 "1021" "売掛金" Asset True
        <> accountEvents 4 "4001" "売上高" Income False


-- | 記録した日と、その日に記録したこと（@number@ は識別子の素）。
data Recorded = Recorded {number :: Int, happenedOn :: Day, contents :: [DomainEvent]}


-- | 5 日おきの掛け売りと、20 日後の回収。2 年分。
bookkeeping :: [Recorded]
bookkeeping =
    concat
        [ [ Recorded i on $
                postedEntryEventsDetailed
                    (1000 + i)
                    on
                    "売上"
                    [ (receivable, Debit, 1000, emptyLineTags, Nothing, Just (addDays 30 on))
                    , (sales, Credit, 1000, emptyLineTags, Nothing, Nothing)
                    ]
          , Recorded (500 + i) (addDays 20 on) $
                postedEntryEventsDetailed
                    (2000 + i)
                    (addDays 20 on)
                    "回収"
                    [ (cash, Debit, 1000, emptyLineTags, Nothing, Nothing)
                    , (receivable, Credit, 1000, emptyLineTags, Nothing, Nothing)
                    ]
                    <> [clearingEvent (3000 + i) receivable (addDays 20 on) [(1000 + i, 1, 2000 + i, 2, 1000)]]
          ]
        | i <- [1 .. 140]
        , let
            on = addDays (5 * fromIntegral i) (day 2025 1 1)
        ]


today :: Day
today = day 2026 12 20


-- | 帳簿を作り、起きた順に記録する。@recordingDay@ は、起きた日から、記録した日を決める。
historyWith :: (Day -> Day) -> IO Records
historyWith recordingDay = do
    created <- map (fmap toList) . take 1 . historyTxs <$> richHistory
    (genesis, opening) <- expectJust "the Tx that creates the book" (find (const True) created)
    let
        records =
            [ (number r, happenedOn r, contents r)
            | d <- [day 2025 1 1 .. today]
            , r <- bookkeeping
            , happenedOn r == d
            ]
        first' = (genesis {txRecordedAt = UTCTime (day 2025 1 1) 0}, opening <> accounts)
        next (header, _) (n, on, events) =
            ( header {
                txId = mkId (900000 + n)
                , txLink = Follows (txId header)
                , txRecordedAt = UTCTime (recordingDay on) 3600
                }
            , events
            )
    pure (scanl next first' records)


reportFrom :: Records -> IO ForecastReport
reportFrom history = do
    state <- expectJust "the whole book" (recordedOn utc history (addDays 1 today))
    pure (forecastReport today defaultSelection (recordedOn utc history) state)


modelOf :: ModelKind -> ForecastReport -> IO ModelReport
modelOf kind = expectJust (show kind) . find ((== kind) . mrKind) . frModels


spec :: Spec
spec = describe "FR-MGT-013 6.24.7.6 予測の検証に使う帳簿" do
    it "その日の終わりまでに記録した分だけを、使う人の時間帯で区切る" do
        history <- historyWith id
        (genesis, opening) <- expectJust "the first Tx" (find (const True) history)
        let
            at time = [(genesis {txRecordedAt = time}, opening)]
            known zone time on = length . bookTransactionIds <$> recordedOn zone (at time) on
            japan = minutesToTimeZone 540
            -- 日本時間の 1 月 6 日 0 時
            midnight = UTCTime (day 2026 1 5) (15 * 3600)
        known japan midnight (day 2026 1 5) `shouldBe` Just 0
        known japan midnight (day 2026 1 6) `shouldBe` Just 1
        known utc midnight (day 2026 1 5) `shouldBe` Just 1
        known japan (UTCTime (day 2026 1 5) (15 * 3600 - 1)) (day 2026 1 5) `shouldBe` Just 1
    it "起きた日に記録していれば、過去の日に立った予測を実績と比べる" do
        report <- historyWith id >>= reportFrom
        survival <- modelOf SurvivalModel report
        monthly <- modelOf BstsModel report
        mrBacktestMae survival `shouldSatisfy` isJust
        mrBacktestMae monthly `shouldSatisfy` isJust
    it "FR-MGT-014 入力にした帳簿の時点を結果に含める" do
        history <- historyWith id
        report <- reportFrom history
        (tip, _) <- lastOf "the records" history
        base <- expectJust "the base of the forecast" (frBase report)
        displayId (txId tip) `shouldSatisfy` T.isInfixOf (T.takeEnd 4 base)
    it "あとからまとめて記録した帳簿は、当時わかっていなかったことで検証しない" do
        prompt <- historyWith id >>= reportFrom
        late <- historyWith (const today) >>= reportFrom
        -- 予測そのものは、いまの記録で同じように出す
        (frBands late, frBaseline late) `shouldBe` (frBands prompt, frBaseline prompt)
        survival <- modelOf SurvivalModel late
        monthly <- modelOf BstsModel late
        [mrBacktestMae survival, mrBaselineMae survival, mrCoverage survival] `shouldSatisfy` all isNothing
        mrBacktestMae monthly `shouldSatisfy` isNothing
        mrAdoptable monthly `shouldBe` Nothing
    it "ひと月遅れで記録していれば、当時の残高と件数の少なさがそのまま検証の誤差になる" do
        prompt <- historyWith id >>= reportFrom >>= modelOf SurvivalModel
        slow <- historyWith (min today . addDays 30) >>= reportFrom >>= modelOf SurvivalModel
        mrBacktestMae slow `shouldSatisfy` isJust
        mrBaselineMae slow `shouldSatisfy` (> mrBaselineMae prompt)
